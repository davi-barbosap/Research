"""Regras de negócio: importação, categorização, consultas, orçamentos, agentes e ações pendentes.

Todas as funções recebem uma conexão SQLite. A API web e o assistente de IA usam as mesmas
funções, então os números que a IA cita são sempre os mesmos que aparecem na tela.
"""

import calendar
import json
import sqlite3
from datetime import date

from .importers import ParsedTransaction, normalize


def brl(cents: int) -> str:
    sign = "-" if cents < 0 else ""
    reais, cent = divmod(abs(cents), 100)
    return f"{sign}R$ {reais:,}".replace(",", ".") + f",{cent:02d}"


def month_range(month: str) -> tuple[str, str]:
    """'2026-11' -> ('2026-11-01', '2026-11-30')."""
    y, m = (int(x) for x in month.split("-"))
    return f"{y:04d}-{m:02d}-01", f"{y:04d}-{m:02d}-{calendar.monthrange(y, m)[1]:02d}"


# ---------------------------------------------------------------- categorias e regras

def category_id(conn: sqlite3.Connection, name: str) -> int:
    row = conn.execute("SELECT id FROM categories WHERE name = ? COLLATE NOCASE", (name,)).fetchone()
    if row:
        return row["id"]
    # Aceita o nome sem acento ("Saude" -> "Saúde").
    for r in conn.execute("SELECT id, name FROM categories"):
        if normalize(r["name"]) == normalize(name):
            return r["id"]
    raise ValueError(f"Categoria não encontrada: {name}")


def list_categories(conn: sqlite3.Connection) -> list[dict]:
    return [dict(r) for r in conn.execute("SELECT id, name, kind FROM categories ORDER BY kind, name")]


def categorize(conn: sqlite3.Connection, description: str) -> int | None:
    desc = normalize(description)
    # Vence o padrão que aparece primeiro na descrição (em geral, o nome do estabelecimento:
    # "IFOOD *RESTAURANTE" é Delivery). Empate: o mais longo ("uber eats" vence "uber").
    best: tuple[int, int, int] | None = None
    for r in conn.execute("SELECT pattern, category_id FROM rules"):
        pos = desc.find(r["pattern"])
        if pos >= 0:
            key = (pos, -len(r["pattern"]), r["category_id"])
            if best is None or key < best:
                best = key
    return best[2] if best else None


def add_rule(conn: sqlite3.Connection, pattern: str, category: str, apply_to_existing: bool = True) -> int:
    """Cria (ou atualiza) uma regra e, opcionalmente, recategoriza transações já importadas."""
    cid = category_id(conn, category)
    pat = normalize(pattern)
    conn.execute(
        "INSERT INTO rules(pattern, category_id) VALUES (?, ?) "
        "ON CONFLICT(pattern) DO UPDATE SET category_id = excluded.category_id",
        (pat, cid),
    )
    changed = 0
    if apply_to_existing:
        for r in conn.execute("SELECT id, description FROM transactions").fetchall():
            if pat in normalize(r["description"]):
                conn.execute("UPDATE transactions SET category_id = ? WHERE id = ?", (cid, r["id"]))
                changed += 1
    conn.commit()
    return changed


# ---------------------------------------------------------------- contas e importação

def get_or_create_account(conn: sqlite3.Connection, name: str, kind: str = "conta") -> int:
    row = conn.execute("SELECT id FROM accounts WHERE name = ?", (name,)).fetchone()
    if row:
        return row["id"]
    cur = conn.execute("INSERT INTO accounts(name, kind) VALUES (?, ?)", (name, kind))
    conn.commit()
    return cur.lastrowid


def import_transactions(conn: sqlite3.Connection, account: str, txs: list[ParsedTransaction],
                        kind: str = "conta") -> dict:
    account_id = get_or_create_account(conn, account, kind)
    inserted = skipped = 0
    for t in txs:
        source = f"{account_id}:{t.source_id}"
        cur = conn.execute(
            "INSERT OR IGNORE INTO transactions(account_id, date, description, amount_cents, category_id, source_id) "
            "VALUES (?, ?, ?, ?, ?, ?)",
            (account_id, t.date, t.description, t.amount_cents, categorize(conn, t.description), source),
        )
        if cur.rowcount:
            inserted += 1
        else:
            skipped += 1
    conn.commit()
    return {"conta": account, "importadas": inserted, "ja_existiam": skipped}


def list_accounts(conn: sqlite3.Connection) -> list[dict]:
    rows = conn.execute(
        "SELECT a.id, a.name, a.kind, COALESCE(SUM(t.amount_cents), 0) AS saldo_cents, COUNT(t.id) AS transacoes "
        "FROM accounts a LEFT JOIN transactions t ON t.account_id = a.id GROUP BY a.id ORDER BY a.name"
    )
    return [dict(r) for r in rows]


# ---------------------------------------------------------------- consultas

def list_transactions(conn: sqlite3.Connection, start: str | None = None, end: str | None = None,
                      category: str | None = None, search: str | None = None,
                      uncategorized: bool = False, limit: int = 100) -> list[dict]:
    sql = (
        "SELECT t.id, t.date, t.description, t.amount_cents, c.name AS category, a.name AS account "
        "FROM transactions t JOIN accounts a ON a.id = t.account_id "
        "LEFT JOIN categories c ON c.id = t.category_id WHERE 1=1"
    )
    params: list = []
    if start:
        sql += " AND t.date >= ?"
        params.append(start)
    if end:
        sql += " AND t.date <= ?"
        params.append(end)
    if category:
        sql += " AND t.category_id = ?"
        params.append(category_id(conn, category))
    if uncategorized:
        sql += " AND t.category_id IS NULL"
    rows = [dict(r) for r in conn.execute(sql + " ORDER BY t.date DESC, t.id DESC", params)]
    if search:
        q = normalize(search)
        rows = [r for r in rows if q in normalize(r["description"])]
    return rows[: max(1, min(limit, 500))]


def spending_by_category(conn: sqlite3.Connection, start: str, end: str) -> list[dict]:
    """Gastos (saídas) por categoria no período, sem contar transferências entre contas."""
    rows = conn.execute(
        "SELECT COALESCE(c.name, 'Sem categoria') AS category, -SUM(t.amount_cents) AS total_cents, "
        "COUNT(*) AS transacoes "
        "FROM transactions t LEFT JOIN categories c ON c.id = t.category_id "
        "WHERE t.date BETWEEN ? AND ? AND t.amount_cents < 0 "
        "AND COALESCE(c.kind, 'despesa') = 'despesa' "
        "GROUP BY category ORDER BY total_cents DESC",
        (start, end),
    )
    return [dict(r) for r in rows]


def period_summary(conn: sqlite3.Connection, start: str, end: str) -> dict:
    row = conn.execute(
        "SELECT "
        " COALESCE(SUM(CASE WHEN t.amount_cents > 0 AND COALESCE(c.kind,'receita') = 'receita' "
        "     THEN t.amount_cents END), 0) AS receitas, "
        " COALESCE(SUM(CASE WHEN t.amount_cents < 0 AND COALESCE(c.kind,'despesa') = 'despesa' "
        "     THEN -t.amount_cents END), 0) AS despesas, "
        " COUNT(*) AS transacoes "
        "FROM transactions t LEFT JOIN categories c ON c.id = t.category_id "
        "WHERE t.date BETWEEN ? AND ?",
        (start, end),
    ).fetchone()
    receitas, despesas = row["receitas"], row["despesas"]
    return {
        "inicio": start,
        "fim": end,
        "receitas_cents": receitas,
        "despesas_cents": despesas,
        "resultado_cents": receitas - despesas,
        "transacoes": row["transacoes"],
    }


def monthly_trend(conn: sqlite3.Connection, months: int = 6, category: str | None = None) -> list[dict]:
    sql = (
        "SELECT substr(t.date, 1, 7) AS mes, "
        " COALESCE(SUM(CASE WHEN t.amount_cents < 0 THEN -t.amount_cents END), 0) AS despesas_cents, "
        " COALESCE(SUM(CASE WHEN t.amount_cents > 0 THEN t.amount_cents END), 0) AS receitas_cents "
        "FROM transactions t LEFT JOIN categories c ON c.id = t.category_id "
        "WHERE COALESCE(c.kind, '') != 'transferencia'"
    )
    params: list = []
    if category:
        sql += " AND t.category_id = ?"
        params.append(category_id(conn, category))
    sql += " GROUP BY mes ORDER BY mes DESC LIMIT ?"
    params.append(max(1, min(months, 36)))
    return list(reversed([dict(r) for r in conn.execute(sql, params)]))


# ---------------------------------------------------------------- orçamentos

def set_budget(conn: sqlite3.Connection, category: str, monthly_limit_cents: int) -> None:
    cid = category_id(conn, category)
    if monthly_limit_cents <= 0:
        conn.execute("DELETE FROM budgets WHERE category_id = ?", (cid,))
    else:
        conn.execute(
            "INSERT INTO budgets(category_id, monthly_limit_cents) VALUES (?, ?) "
            "ON CONFLICT(category_id) DO UPDATE SET monthly_limit_cents = excluded.monthly_limit_cents",
            (cid, monthly_limit_cents),
        )
    conn.commit()


def budget_status(conn: sqlite3.Connection, month: str) -> list[dict]:
    start, end = month_range(month)
    spent = {r["category"]: r["total_cents"] for r in spending_by_category(conn, start, end)}
    out = []
    for r in conn.execute(
        "SELECT c.name, b.monthly_limit_cents FROM budgets b JOIN categories c ON c.id = b.category_id ORDER BY c.name"
    ):
        used = spent.get(r["name"], 0)
        limit = r["monthly_limit_cents"]
        out.append({
            "categoria": r["name"],
            "limite_cents": limit,
            "gasto_cents": used,
            "restante_cents": limit - used,
            "percentual": round(100 * used / limit, 1) if limit else None,
            "estourado": used > limit,
        })
    return out


# ---------------------------------------------------------------- transações (edição)

def set_transaction_category(conn: sqlite3.Connection, transaction_id: int, category: str) -> None:
    cid = category_id(conn, category)
    cur = conn.execute("UPDATE transactions SET category_id = ? WHERE id = ?", (cid, transaction_id))
    if cur.rowcount == 0:
        raise ValueError(f"Transação {transaction_id} não encontrada")
    conn.commit()


# ---------------------------------------------------------------- agentes personalizados

def list_agents(conn: sqlite3.Connection) -> list[dict]:
    return [dict(r) for r in conn.execute("SELECT id, name, instructions FROM agents ORDER BY name")]


def save_agent(conn: sqlite3.Connection, name: str, instructions: str) -> int:
    conn.execute(
        "INSERT INTO agents(name, instructions) VALUES (?, ?) "
        "ON CONFLICT(name) DO UPDATE SET instructions = excluded.instructions",
        (name.strip(), instructions.strip()),
    )
    conn.commit()
    return conn.execute("SELECT id FROM agents WHERE name = ?", (name.strip(),)).fetchone()["id"]


def delete_agent(conn: sqlite3.Connection, agent_id: int) -> None:
    conn.execute("DELETE FROM agents WHERE id = ?", (agent_id,))
    conn.commit()


# ---------------------------------------------------------------- ações pendentes (confirmação explícita)

def propose_action(conn: sqlite3.Connection, kind: str, payload: dict, summary: str) -> int:
    cur = conn.execute(
        "INSERT INTO pending_actions(kind, payload, summary) VALUES (?, ?, ?)",
        (kind, json.dumps(payload, ensure_ascii=False), summary),
    )
    conn.commit()
    return cur.lastrowid


def list_pending_actions(conn: sqlite3.Connection) -> list[dict]:
    return [dict(r) for r in conn.execute(
        "SELECT id, kind, summary, created_at FROM pending_actions WHERE status = 'pendente' ORDER BY id"
    )]


def resolve_action(conn: sqlite3.Connection, action_id: int, approve: bool) -> dict:
    row = conn.execute("SELECT * FROM pending_actions WHERE id = ?", (action_id,)).fetchone()
    if not row or row["status"] != "pendente":
        raise ValueError("Ação não encontrada ou já resolvida")
    result: dict = {"id": action_id, "resumo": row["summary"]}
    if approve:
        payload = json.loads(row["payload"])
        if row["kind"] == "set_budget":
            set_budget(conn, payload["category"], payload["monthly_limit_cents"])
        elif row["kind"] == "set_transaction_category":
            set_transaction_category(conn, payload["transaction_id"], payload["category"])
        elif row["kind"] == "add_rule":
            result["recategorizadas"] = add_rule(conn, payload["pattern"], payload["category"])
        else:
            raise ValueError(f"Tipo de ação desconhecido: {row['kind']}")
    status = "confirmada" if approve else "recusada"
    conn.execute("UPDATE pending_actions SET status = ? WHERE id = ?", (status, action_id))
    conn.commit()
    result["status"] = status
    return result


def today() -> str:
    return date.today().isoformat()
