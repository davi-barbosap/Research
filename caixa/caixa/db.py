"""Banco de dados local (SQLite). Valores monetários são guardados em centavos (int)."""

import sqlite3
from pathlib import Path

SCHEMA = """
CREATE TABLE IF NOT EXISTS accounts (
    id    INTEGER PRIMARY KEY,
    name  TEXT NOT NULL UNIQUE,
    kind  TEXT NOT NULL DEFAULT 'conta'          -- conta | cartao
);

CREATE TABLE IF NOT EXISTS categories (
    id    INTEGER PRIMARY KEY,
    name  TEXT NOT NULL UNIQUE,
    kind  TEXT NOT NULL DEFAULT 'despesa'        -- despesa | receita | transferencia
);

CREATE TABLE IF NOT EXISTS rules (
    id           INTEGER PRIMARY KEY,
    pattern      TEXT NOT NULL UNIQUE,           -- trecho da descrição, sem acento, minúsculo
    category_id  INTEGER NOT NULL REFERENCES categories(id)
);

CREATE TABLE IF NOT EXISTS transactions (
    id            INTEGER PRIMARY KEY,
    account_id    INTEGER NOT NULL REFERENCES accounts(id),
    date          TEXT NOT NULL,                 -- AAAA-MM-DD
    description   TEXT NOT NULL,
    amount_cents  INTEGER NOT NULL,              -- negativo = saída, positivo = entrada
    category_id   INTEGER REFERENCES categories(id),
    source_id     TEXT NOT NULL UNIQUE,          -- evita importar a mesma transação duas vezes
    created_at    TEXT NOT NULL DEFAULT (datetime('now'))
);
CREATE INDEX IF NOT EXISTS idx_tx_date ON transactions(date);

CREATE TABLE IF NOT EXISTS budgets (
    category_id          INTEGER PRIMARY KEY REFERENCES categories(id),
    monthly_limit_cents  INTEGER NOT NULL
);

CREATE TABLE IF NOT EXISTS agents (
    id            INTEGER PRIMARY KEY,
    name          TEXT NOT NULL UNIQUE,
    instructions  TEXT NOT NULL,
    created_at    TEXT NOT NULL DEFAULT (datetime('now'))
);

CREATE TABLE IF NOT EXISTS pending_actions (
    id          INTEGER PRIMARY KEY,
    kind        TEXT NOT NULL,
    payload     TEXT NOT NULL,                   -- JSON
    summary     TEXT NOT NULL,
    status      TEXT NOT NULL DEFAULT 'pendente', -- pendente | confirmada | recusada
    created_at  TEXT NOT NULL DEFAULT (datetime('now'))
);
"""

DEFAULT_CATEGORIES = [
    ("Alimentação", "despesa"),
    ("Mercado", "despesa"),
    ("Delivery", "despesa"),
    ("Transporte", "despesa"),
    ("Moradia", "despesa"),
    ("Contas e serviços", "despesa"),
    ("Saúde", "despesa"),
    ("Educação", "despesa"),
    ("Lazer", "despesa"),
    ("Assinaturas", "despesa"),
    ("Compras", "despesa"),
    ("Tarifas bancárias", "despesa"),
    ("Outros", "despesa"),
    ("Salário", "receita"),
    ("Outras receitas", "receita"),
    ("Transferências", "transferencia"),
]

# Regras iniciais: trecho da descrição (sem acento, minúsculo) -> categoria.
DEFAULT_RULES = {
    "ifood": "Delivery",
    "rappi": "Delivery",
    "ze delivery": "Delivery",
    "uber eats": "Delivery",
    "uber": "Transporte",
    "99app": "Transporte",
    "99 pop": "Transporte",
    "posto": "Transporte",
    "shell": "Transporte",
    "ipiranga": "Transporte",
    "estacionamento": "Transporte",
    "supermercado": "Mercado",
    "mercado": "Mercado",
    "carrefour": "Mercado",
    "assai": "Mercado",
    "atacadao": "Mercado",
    "pao de acucar": "Mercado",
    "padaria": "Alimentação",
    "restaurante": "Alimentação",
    "lanchonete": "Alimentação",
    "aluguel": "Moradia",
    "condominio": "Moradia",
    "enel": "Contas e serviços",
    "light": "Contas e serviços",
    "sabesp": "Contas e serviços",
    "vivo": "Contas e serviços",
    "claro": "Contas e serviços",
    "tim ": "Contas e serviços",
    "farmacia": "Saúde",
    "drogaria": "Saúde",
    "droga raia": "Saúde",
    "drogasil": "Saúde",
    "netflix": "Assinaturas",
    "spotify": "Assinaturas",
    "amazon prime": "Assinaturas",
    "disney": "Assinaturas",
    "youtube": "Assinaturas",
    "icloud": "Assinaturas",
    "amazon": "Compras",
    "mercadolivre": "Compras",
    "mercado livre": "Compras",
    "shopee": "Compras",
    "magalu": "Compras",
    "tarifa": "Tarifas bancárias",
    "anuidade": "Tarifas bancárias",
    "iof": "Tarifas bancárias",
    "salario": "Salário",
    "pagamento de salario": "Salário",
    # Pix e TED não viram "Transferências" automaticamente: no Brasil muita despesa real
    # (aluguel, diarista, compras) é paga por Pix. Transferência entre contas próprias você
    # marca com uma regra sua. O pagamento da fatura do cartão já é transferência, para não
    # contar o mesmo gasto duas vezes (na fatura e no extrato).
    "pagamento de fatura": "Transferências",
    "pagamento fatura": "Transferências",
    "pagto fatura": "Transferências",
}


def connect(path: str | Path) -> sqlite3.Connection:
    conn = sqlite3.connect(str(path), check_same_thread=False)
    conn.row_factory = sqlite3.Row
    conn.execute("PRAGMA foreign_keys = ON")
    return conn


def init_db(conn: sqlite3.Connection) -> None:
    conn.executescript(SCHEMA)
    if conn.execute("SELECT COUNT(*) FROM categories").fetchone()[0] == 0:
        conn.executemany("INSERT INTO categories(name, kind) VALUES (?, ?)", DEFAULT_CATEGORIES)
        ids = {r["name"]: r["id"] for r in conn.execute("SELECT id, name FROM categories")}
        conn.executemany(
            "INSERT INTO rules(pattern, category_id) VALUES (?, ?)",
            [(p, ids[c]) for p, c in DEFAULT_RULES.items()],
        )
    conn.commit()
