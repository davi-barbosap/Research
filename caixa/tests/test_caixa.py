from pathlib import Path
from types import SimpleNamespace

import pytest
from starlette.testclient import TestClient

from caixa import db, finance
from caixa.app import create_app
from caixa.assistant import Assistant
from caixa.importers import parse_amount, parse_csv, parse_date, parse_ofx, parse_statement

EXEMPLOS = Path(__file__).resolve().parent.parent / "exemplos"


@pytest.fixture
def conn(tmp_path):
    c = db.connect(tmp_path / "t.db")
    db.init_db(c)
    return c


def load_examples(conn):
    finance.import_transactions(conn, "Banco", parse_statement("x.ofx", (EXEMPLOS / "extrato_exemplo.ofx").read_bytes()))
    finance.import_transactions(
        conn, "Cartão", parse_statement("x.csv", (EXEMPLOS / "fatura_cartao_exemplo.csv").read_bytes(), card=True),
        kind="cartao",
    )


# ---------------------------------------------------------------- importação

@pytest.mark.parametrize("raw,cents", [
    ("1.234,56", 123456), ("-1234.56", -123456), ("R$ 12,30", 1230),
    ("(12,30)", -1230), ("1,234.56", 123456), ("-0,99", -99), ("100", 10000),
])
def test_parse_amount(raw, cents):
    assert parse_amount(raw) == cents


def test_parse_date():
    assert parse_date("05/11/2026") == "2026-11-05"
    assert parse_date("2026-11-05") == "2026-11-05"


def test_parse_ofx_sgml():
    txs = parse_ofx((EXEMPLOS / "extrato_exemplo.ofx").read_text())
    assert len(txs) == 10
    assert txs[0].date == "2026-11-05" and txs[0].amount_cents == 650000
    assert txs[0].source_id == "ofx:EX001"


def test_parse_ofx_xml():
    xml = ("<OFX><BANKTRANLIST><STMTTRN><TRNTYPE>DEBIT</TRNTYPE><DTPOSTED>20261101</DTPOSTED>"
           "<TRNAMT>-10.50</TRNAMT><FITID>A1</FITID><NAME>Padaria</NAME></STMTTRN></BANKTRANLIST></OFX>")
    [t] = parse_ofx(xml)
    assert (t.date, t.amount_cents, t.description) == ("2026-11-01", -1050, "Padaria")


def test_parse_csv_card_inverts_sign():
    txs = parse_csv((EXEMPLOS / "fatura_cartao_exemplo.csv").read_text(), card=True)
    assert [t.amount_cents for t in txs] == [-1990, -18000, -4850, -29999, -1240]


def test_parse_csv_semicolon_brazilian():
    content = "Data;Descrição;Valor\n01/11/2026;Farmácia X;-25,90\n01/11/2026;Farmácia X;-25,90\n"
    txs = parse_csv(content)
    assert [t.amount_cents for t in txs] == [-2590, -2590]
    # Duas compras iguais no mesmo dia continuam sendo duas transações.
    assert txs[0].source_id != txs[1].source_id


def test_parse_csv_missing_columns():
    with pytest.raises(ValueError):
        parse_csv("foo,bar\n1,2\n")


def test_import_is_idempotent(conn):
    txs = parse_ofx((EXEMPLOS / "extrato_exemplo.ofx").read_text())
    assert finance.import_transactions(conn, "Banco", txs)["importadas"] == 10
    again = finance.import_transactions(conn, "Banco", txs)
    assert again == {"conta": "Banco", "importadas": 0, "ja_existiam": 10}


# ---------------------------------------------------------------- categorização e consultas

def test_categorize_prefers_longest_pattern(conn):
    name = {c["id"]: c["name"] for c in finance.list_categories(conn)}
    assert name[finance.categorize(conn, "UBER EATS *LANCHE")] == "Delivery"
    assert name[finance.categorize(conn, "UBER *TRIP")] == "Transporte"
    assert name[finance.categorize(conn, "MERCADO LIVRE")] == "Compras"
    assert name[finance.categorize(conn, "IFOOD *RESTAURANTE SABOR")] == "Delivery"
    assert finance.categorize(conn, "LOJA DO JOAO") is None


def test_summary_excludes_transfers(conn):
    load_examples(conn)
    s = finance.period_summary(conn, "2026-11-01", "2026-11-30")
    assert s["receitas_cents"] == 650000
    # O aluguel pago por Pix é despesa (Moradia), não transferência.
    expected = 180000 + 38940 + 5490 + 2375 + 12990 + 3990 + 7230 + 4500 + 21000 + 1990 + 18000 + 4850 + 29999 + 1240
    assert s["despesas_cents"] == expected
    cats = {c["category"]: c["total_cents"] for c in finance.spending_by_category(conn, "2026-11-01", "2026-11-30")}
    assert cats["Delivery"] == 5490 + 7230 + 4850
    assert cats["Sem categoria"] == 21000
    assert cats["Moradia"] == 180000


def test_card_bill_payment_is_not_expense(conn):
    finance.import_transactions(conn, "Banco", parse_csv(
        "Data;Descrição;Valor\n10/11/2026;Pagamento de fatura;-500,00\n10/11/2026;Padaria;-10,00\n"))
    assert finance.period_summary(conn, "2026-11-01", "2026-11-30")["despesas_cents"] == 1000


def test_rule_recategorizes_existing(conn):
    load_examples(conn)
    assert finance.add_rule(conn, "Loja do João", "Compras") == 1
    cats = {c["category"]: c["total_cents"] for c in finance.spending_by_category(conn, "2026-11-01", "2026-11-30")}
    assert cats["Compras"] == 29999 + 21000
    assert "Sem categoria" not in cats


def test_budget_status(conn):
    load_examples(conn)
    finance.set_budget(conn, "Delivery", 15000)
    [b] = finance.budget_status(conn, "2026-11")
    assert b["gasto_cents"] == 17570 and b["estourado"] is True
    finance.set_budget(conn, "Delivery", 0)
    assert finance.budget_status(conn, "2026-11") == []


def test_category_lookup_ignores_accents(conn):
    assert finance.category_id(conn, "saude") == finance.category_id(conn, "Saúde")


def test_brl():
    assert finance.brl(123456) == "R$ 1.234,56"
    assert finance.brl(-5) == "-R$ 0,05"


# ---------------------------------------------------------------- assistente (com cliente falso)

def block(type_, **kw):
    return SimpleNamespace(type=type_, **kw)


class FakeClient:
    """Imita client.beta.messages.create devolvendo respostas pré-definidas."""

    def __init__(self, responses):
        self.responses = list(responses)
        self.calls = []
        self.beta = SimpleNamespace(messages=SimpleNamespace(create=self._create))

    def _create(self, **kwargs):
        # Copia a lista: o assistente continua acrescentando mensagens nela depois.
        self.calls.append({**kwargs, "messages": list(kwargs["messages"])})
        return self.responses.pop(0)


def test_assistant_runs_tools_and_answers(conn):
    load_examples(conn)
    client = FakeClient([
        SimpleNamespace(stop_reason="tool_use", content=[
            block("thinking", thinking=""),
            block("tool_use", id="t1", name="gastos_por_categoria", input={"inicio": "2026-11-01", "fim": "2026-11-30"}),
            block("tool_use", id="t2", name="ferramenta_que_nao_existe", input={}),
        ]),
        SimpleNamespace(stop_reason="end_turn", content=[block("text", text="Você gastou R$ 175,70 com delivery.")]),
    ])
    out = Assistant(conn, client=client).chat("c1", "quanto gastei com delivery?")
    assert out["resposta"] == "Você gastou R$ 175,70 com delivery."
    assert [t["ok"] for t in out["ferramentas"]] == [True, False]

    second = client.calls[1]
    assert second["model"] == "claude-opus-5-5"
    assert second["thinking"] == {"type": "adaptive"}
    # Os dois resultados voltam numa única mensagem, e o erro vem marcado.
    results = second["messages"][-1]["content"]
    assert [r["tool_use_id"] for r in results] == ["t1", "t2"]
    assert '"Delivery"' in results[0]["content"] and results[1]["is_error"] is True


def test_write_tools_only_propose(conn):
    load_examples(conn)
    client = FakeClient([
        SimpleNamespace(stop_reason="tool_use", content=[
            block("tool_use", id="t1", name="propor_orcamento", input={"categoria": "Delivery", "limite_mensal_cents": 30000}),
        ]),
        SimpleNamespace(stop_reason="end_turn", content=[block("text", text="Criei o pedido; confirme na tela.")]),
    ])
    Assistant(conn, client=client).chat("c1", "limite de 300 pro delivery")
    assert finance.budget_status(conn, "2026-11") == []  # nada mudou ainda
    [pending] = finance.list_pending_actions(conn)
    assert "R$ 300,00" in pending["summary"]
    finance.resolve_action(conn, pending["id"], approve=True)
    assert finance.budget_status(conn, "2026-11")[0]["limite_cents"] == 30000
    with pytest.raises(ValueError):
        finance.resolve_action(conn, pending["id"], approve=True)


def test_custom_agent_instructions_in_system_prompt(conn):
    client = FakeClient([SimpleNamespace(stop_reason="end_turn", content=[block("text", text="ok")])])
    agent = {"id": 1, "name": "Delivery", "instructions": "Meta: no máximo R$ 400 por mês."}
    Assistant(conn, client=client).chat("c1", "oi", agent)
    assert "Meta: no máximo R$ 400 por mês." in client.calls[0]["system"]


def test_refusal(conn):
    client = FakeClient([SimpleNamespace(stop_reason="refusal", content=[])])
    out = Assistant(conn, client=client).chat("c1", "?")
    assert "Não consigo" in out["resposta"]


# ---------------------------------------------------------------- API web

def test_web_flow(tmp_path):
    client = FakeClient([SimpleNamespace(stop_reason="end_turn", content=[block("text", text="Olá!")])])
    app = create_app(str(tmp_path / "w.db"), client=client)
    with TestClient(app) as http:
        assert "Caixa" in http.get("/").text
        r = http.post("/api/importar", data={"conta": "Banco"},
                      files={"arquivo": ("e.ofx", (EXEMPLOS / "extrato_exemplo.ofx").read_bytes())})
        assert r.json()["importadas"] == 10
        resumo = http.get("/api/resumo?mes=2026-11").json()
        assert resumo["resumo"]["receitas_cents"] == 650000

        tx = next(t for t in http.get("/api/transacoes?busca=loja").json())
        r = http.patch(f"/api/transacoes/{tx['id']}", json={"categoria": "Compras"})
        assert r.status_code == 200

        assert http.post("/api/orcamentos", json={"categoria": "Delivery", "limite": "200"}).status_code == 200
        assert http.post("/api/agentes", json={"nome": "Metas", "instrucoes": "Foco em poupar"}).status_code == 200
        agent_id = http.get("/api/agentes").json()[0]["id"]

        r = http.post("/api/chat", json={"mensagem": "oi", "agente_id": agent_id})
        assert r.json()["resposta"] == "Olá!"
        assert "Foco em poupar" in client.calls[0]["system"]

        assert http.post("/api/importar", data={"conta": ""}).status_code == 400
        assert http.get("/api/resumo?mes=xx").status_code == 400
