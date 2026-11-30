"""Servidor web local (Starlette). Rode com:  python -m caixa"""

import os
from datetime import date
from pathlib import Path

from starlette.applications import Starlette
from starlette.requests import Request
from starlette.responses import FileResponse, JSONResponse
from starlette.routing import Mount, Route
from starlette.staticfiles import StaticFiles

from . import db, finance
from .assistant import Assistant
from .importers import parse_statement

STATIC = Path(__file__).parent / "static"


def _err(msg: str, status: int = 400) -> JSONResponse:
    return JSONResponse({"erro": msg}, status_code=status)


def create_app(db_path: str | None = None, client=None) -> Starlette:
    conn = db.connect(db_path or os.environ.get("CAIXA_DB", "caixa.db"))
    db.init_db(conn)
    assistant = Assistant(conn, client=client)

    async def index(request: Request):
        return FileResponse(STATIC / "index.html")

    async def summary(request: Request):
        month = request.query_params.get("mes") or date.today().strftime("%Y-%m")
        try:
            start, end = finance.month_range(month)
        except ValueError:
            return _err("Mês inválido, use AAAA-MM")
        return JSONResponse({
            "mes": month,
            "resumo": finance.period_summary(conn, start, end),
            "categorias": finance.spending_by_category(conn, start, end),
            "orcamentos": finance.budget_status(conn, month),
            "tendencia": finance.monthly_trend(conn, 6),
            "contas": finance.list_accounts(conn),
        })

    async def transactions(request: Request):
        q = request.query_params
        try:
            rows = finance.list_transactions(
                conn, start=q.get("inicio"), end=q.get("fim"), category=q.get("categoria"),
                search=q.get("busca"), uncategorized=q.get("sem_categoria") == "1",
                limit=int(q.get("limite", 200)),
            )
        except ValueError as exc:
            return _err(str(exc))
        return JSONResponse(rows)

    async def update_transaction(request: Request):
        body = await request.json()
        try:
            finance.set_transaction_category(conn, int(request.path_params["tid"]), body["categoria"])
            if body.get("criar_regra") and body.get("trecho"):
                finance.add_rule(conn, body["trecho"], body["categoria"])
        except (ValueError, KeyError) as exc:
            return _err(str(exc))
        return JSONResponse({"ok": True})

    async def categories(request: Request):
        return JSONResponse(finance.list_categories(conn))

    async def import_statement(request: Request):
        form = await request.form()
        upload = form.get("arquivo")
        account = (form.get("conta") or "").strip()
        if upload is None or not hasattr(upload, "read"):
            return _err("Envie um arquivo .ofx ou .csv no campo 'arquivo'")
        if not account:
            return _err("Informe o nome da conta")
        card = form.get("cartao") == "1"
        try:
            txs = parse_statement(upload.filename or "", await upload.read(), card=card)
        except ValueError as exc:
            return _err(str(exc))
        if not txs:
            return _err("Nenhuma transação encontrada no arquivo")
        result = finance.import_transactions(conn, account, txs, kind="cartao" if card else "conta")
        return JSONResponse(result)

    async def budgets(request: Request):
        body = await request.json()
        try:
            finance.set_budget(conn, body["categoria"], int(round(float(body["limite"]) * 100)))
        except (ValueError, KeyError) as exc:
            return _err(str(exc))
        return JSONResponse({"ok": True})

    async def agents(request: Request):
        if request.method == "POST":
            body = await request.json()
            if not body.get("nome") or not body.get("instrucoes"):
                return _err("Informe nome e instruções")
            return JSONResponse({"id": finance.save_agent(conn, body["nome"], body["instrucoes"])})
        return JSONResponse(finance.list_agents(conn))

    async def delete_agent(request: Request):
        finance.delete_agent(conn, int(request.path_params["aid"]))
        return JSONResponse({"ok": True})

    async def chat(request: Request):
        body = await request.json()
        text = (body.get("mensagem") or "").strip()
        if not text:
            return _err("Mensagem vazia")
        agent = None
        if body.get("agente_id"):
            agent = next((a for a in finance.list_agents(conn) if a["id"] == int(body["agente_id"])), None)
        conv = str(body.get("conversa") or "padrao")
        try:
            result = assistant.chat(conv, text, agent)
        except ImportError:
            return _err("Instale o SDK: pip install anthropic", 500)
        except Exception as exc:  # erros da API (chave ausente, limite de uso etc.)
            assistant.reset(conv)
            return _err(f"Falha ao falar com a IA: {exc}", 502)
        result["acoes_pendentes"] = finance.list_pending_actions(conn)
        return JSONResponse(result)

    async def reset_chat(request: Request):
        body = await request.json()
        assistant.reset(str(body.get("conversa") or "padrao"))
        return JSONResponse({"ok": True})

    async def pending(request: Request):
        return JSONResponse(finance.list_pending_actions(conn))

    async def resolve(request: Request):
        body = await request.json()
        try:
            out = finance.resolve_action(conn, int(request.path_params["aid"]), bool(body.get("aprovar")))
        except ValueError as exc:
            return _err(str(exc))
        return JSONResponse(out)

    routes = [
        Route("/", index),
        Route("/api/resumo", summary),
        Route("/api/transacoes", transactions),
        Route("/api/transacoes/{tid:int}", update_transaction, methods=["PATCH"]),
        Route("/api/categorias", categories),
        Route("/api/importar", import_statement, methods=["POST"]),
        Route("/api/orcamentos", budgets, methods=["POST"]),
        Route("/api/agentes", agents, methods=["GET", "POST"]),
        Route("/api/agentes/{aid:int}", delete_agent, methods=["DELETE"]),
        Route("/api/chat", chat, methods=["POST"]),
        Route("/api/chat/limpar", reset_chat, methods=["POST"]),
        Route("/api/acoes", pending),
        Route("/api/acoes/{aid:int}", resolve, methods=["POST"]),
        Mount("/static", StaticFiles(directory=STATIC), name="static"),
    ]
    app = Starlette(routes=routes)
    app.state.conn = conn
    app.state.assistant = assistant
    return app
