"""Assistente financeiro conversacional usando a API do Claude com ferramentas (tool use).

O modelo nunca calcula valores sozinho: ele chama as ferramentas abaixo, que consultam o
SQLite local. Ferramentas que alteram dados não executam nada: só registram uma "ação
pendente", que você confirma ou recusa na interface.
"""

import json
import sqlite3
from typing import Any

from . import finance

MODEL = "claude-opus-5-5"
MAX_TOOL_ROUNDS = 10

BASE_SYSTEM_PROMPT = """\
Você é o Caixa, um assistente de finanças pessoais que conversa em português do Brasil.
Você tem acesso, por ferramentas, ao banco de dados local com as contas, transações,
categorias e orçamentos do usuário.

Como trabalhar:
- Todo número que você citar (gastos, saldos, totais, percentuais) deve vir de uma ferramenta.
  Nunca estime nem invente valores. Se faltarem dados, diga isso.
- Valores monetários vêm em centavos nas ferramentas; mostre-os em reais (ex.: R$ 1.234,56).
- Transferências entre contas e pagamento de fatura não são gasto; as ferramentas já as excluem.
- Para mudar qualquer coisa (orçamento, categoria, regra), use as ferramentas "propor_*".
  Elas não alteram nada: criam um pedido que o usuário confirma na tela. Diga isso ao usuário.
- Seja direto: responda à pergunta primeiro, depois dê no máximo um ou dois destaques úteis.
- Você não dá recomendação de investimento específica; pode explicar conceitos.
"""

TOOLS: list[dict[str, Any]] = [
    {
        "name": "resumo_periodo",
        "description": "Receitas, despesas e resultado (receitas - despesas) entre duas datas.",
        "input_schema": {
            "type": "object",
            "properties": {
                "inicio": {"type": "string", "description": "Data inicial AAAA-MM-DD"},
                "fim": {"type": "string", "description": "Data final AAAA-MM-DD"},
            },
            "required": ["inicio", "fim"],
        },
    },
    {
        "name": "gastos_por_categoria",
        "description": "Total gasto por categoria entre duas datas, do maior para o menor.",
        "input_schema": {
            "type": "object",
            "properties": {
                "inicio": {"type": "string", "description": "Data inicial AAAA-MM-DD"},
                "fim": {"type": "string", "description": "Data final AAAA-MM-DD"},
            },
            "required": ["inicio", "fim"],
        },
    },
    {
        "name": "listar_transacoes",
        "description": (
            "Lista transações com filtros opcionais. Use 'busca' para procurar por texto na descrição "
            "(ex.: 'ifood') e 'sem_categoria' para achar transações não categorizadas."
        ),
        "input_schema": {
            "type": "object",
            "properties": {
                "inicio": {"type": "string", "description": "Data inicial AAAA-MM-DD"},
                "fim": {"type": "string", "description": "Data final AAAA-MM-DD"},
                "categoria": {"type": "string"},
                "busca": {"type": "string"},
                "sem_categoria": {"type": "boolean"},
                "limite": {"type": "integer", "description": "Máximo de linhas (padrão 50)"},
            },
        },
    },
    {
        "name": "tendencia_mensal",
        "description": "Despesas e receitas mês a mês nos últimos N meses, opcionalmente de uma categoria.",
        "input_schema": {
            "type": "object",
            "properties": {
                "meses": {"type": "integer", "description": "Quantidade de meses (padrão 6)"},
                "categoria": {"type": "string"},
            },
        },
    },
    {
        "name": "status_orcamentos",
        "description": "Para um mês, compara o gasto de cada categoria com o orçamento definido.",
        "input_schema": {
            "type": "object",
            "properties": {"mes": {"type": "string", "description": "Mês no formato AAAA-MM"}},
            "required": ["mes"],
        },
    },
    {
        "name": "listar_contas_e_categorias",
        "description": "Lista as contas (com saldo calculado das transações importadas) e as categorias existentes.",
        "input_schema": {"type": "object", "properties": {}},
    },
    {
        "name": "propor_orcamento",
        "description": (
            "Propõe definir o limite mensal de uma categoria. Não altera nada até o usuário confirmar. "
            "Limite 0 remove o orçamento."
        ),
        "input_schema": {
            "type": "object",
            "properties": {
                "categoria": {"type": "string"},
                "limite_mensal_cents": {"type": "integer", "description": "Limite em centavos"},
            },
            "required": ["categoria", "limite_mensal_cents"],
        },
    },
    {
        "name": "propor_categoria_transacao",
        "description": "Propõe mudar a categoria de uma transação. Não altera nada até o usuário confirmar.",
        "input_schema": {
            "type": "object",
            "properties": {
                "transacao_id": {"type": "integer"},
                "categoria": {"type": "string"},
            },
            "required": ["transacao_id", "categoria"],
        },
    },
    {
        "name": "propor_regra",
        "description": (
            "Propõe uma regra de categorização automática: toda descrição que contém 'trecho' vai para "
            "'categoria', inclusive as já importadas. Não altera nada até o usuário confirmar."
        ),
        "input_schema": {
            "type": "object",
            "properties": {
                "trecho": {"type": "string"},
                "categoria": {"type": "string"},
            },
            "required": ["trecho", "categoria"],
        },
    },
]


def run_tool(conn: sqlite3.Connection, name: str, args: dict) -> Any:
    """Executa uma ferramenta e devolve um resultado serializável em JSON."""
    if name == "resumo_periodo":
        return finance.period_summary(conn, args["inicio"], args["fim"])
    if name == "gastos_por_categoria":
        return finance.spending_by_category(conn, args["inicio"], args["fim"])
    if name == "listar_transacoes":
        return finance.list_transactions(
            conn,
            start=args.get("inicio"),
            end=args.get("fim"),
            category=args.get("categoria"),
            search=args.get("busca"),
            uncategorized=bool(args.get("sem_categoria")),
            limit=int(args.get("limite") or 50),
        )
    if name == "tendencia_mensal":
        return finance.monthly_trend(conn, int(args.get("meses") or 6), args.get("categoria"))
    if name == "status_orcamentos":
        return finance.budget_status(conn, args["mes"])
    if name == "listar_contas_e_categorias":
        return {"contas": finance.list_accounts(conn), "categorias": finance.list_categories(conn)}

    if name == "propor_orcamento":
        cat, limit = args["categoria"], int(args["limite_mensal_cents"])
        finance.category_id(conn, cat)  # valida antes de propor
        summary = (f"Remover orçamento de {cat}" if limit <= 0
                   else f"Definir orçamento de {cat} em {finance.brl(limit)} por mês")
        aid = finance.propose_action(conn, "set_budget", {"category": cat, "monthly_limit_cents": limit}, summary)
        return {"acao_pendente_id": aid, "resumo": summary, "status": "aguardando confirmação do usuário"}
    if name == "propor_categoria_transacao":
        tid, cat = int(args["transacao_id"]), args["categoria"]
        finance.category_id(conn, cat)
        row = conn.execute("SELECT description, date FROM transactions WHERE id = ?", (tid,)).fetchone()
        if not row:
            raise ValueError(f"Transação {tid} não encontrada")
        summary = f"Mudar '{row['description']}' ({row['date']}) para {cat}"
        aid = finance.propose_action(conn, "set_transaction_category",
                                     {"transaction_id": tid, "category": cat}, summary)
        return {"acao_pendente_id": aid, "resumo": summary, "status": "aguardando confirmação do usuário"}
    if name == "propor_regra":
        trecho, cat = args["trecho"], args["categoria"]
        finance.category_id(conn, cat)
        summary = f"Categorizar como {cat} toda descrição que contém '{trecho}'"
        aid = finance.propose_action(conn, "add_rule", {"pattern": trecho, "category": cat}, summary)
        return {"acao_pendente_id": aid, "resumo": summary, "status": "aguardando confirmação do usuário"}
    raise ValueError(f"Ferramenta desconhecida: {name}")


def system_prompt(agent: dict | None) -> str:
    prompt = BASE_SYSTEM_PROMPT
    if agent:
        prompt += (
            f"\nVocê está atuando como o agente personalizado \"{agent['name']}\", criado pelo usuário. "
            f"Instruções do usuário para este agente:\n{agent['instructions']}\n"
        )
    # A data fica no fim para não atrapalhar o cache do restante do prompt.
    return prompt + f"\nHoje é {finance.today()}."


class Assistant:
    """Mantém as conversas em memória e executa o ciclo de ferramentas."""

    def __init__(self, conn: sqlite3.Connection, client: Any = None, model: str = MODEL):
        self.conn = conn
        self.model = model
        self._client = client
        self.conversations: dict[str, list] = {}

    @property
    def client(self):
        if self._client is None:
            import anthropic  # importado só quando o chat é usado

            self._client = anthropic.Anthropic()
        return self._client

    def reset(self, conversation_id: str) -> None:
        self.conversations.pop(conversation_id, None)

    def _create(self, system: str, messages: list):
        return self.client.beta.messages.create(
            model=self.model,
            max_tokens=16000,
            system=system,
            tools=TOOLS,
            messages=messages,
            thinking={"type": "adaptive"},
            output_config={"effort": "medium"},
            # Se o pedido for recusado por um classificador de segurança, a API tenta de novo
            # em outro modelo automaticamente.
            betas=["server-side-fallback-2026-07-01"],
            fallbacks="default",
        )

    def chat(self, conversation_id: str, text: str, agent: dict | None = None) -> dict:
        messages = self.conversations.setdefault(conversation_id, [])
        messages.append({"role": "user", "content": text})
        system = system_prompt(agent)
        tool_calls: list[dict] = []

        for _ in range(MAX_TOOL_ROUNDS):
            response = self._create(system, messages)
            # Guardar o conteúdo completo (inclusive blocos de raciocínio) para o próximo turno.
            messages.append({"role": "assistant", "content": response.content})

            if response.stop_reason == "refusal":
                return {"resposta": "Não consigo ajudar com esse pedido.", "ferramentas": tool_calls}
            if response.stop_reason == "pause_turn":
                continue
            if response.stop_reason != "tool_use":
                answer = "".join(b.text for b in response.content if b.type == "text").strip()
                if response.stop_reason == "max_tokens":
                    answer += "\n\n(Resposta interrompida por limite de tamanho.)"
                return {"resposta": answer, "ferramentas": tool_calls}

            results = []
            for block in response.content:
                if block.type != "tool_use":
                    continue
                args = block.input if isinstance(block.input, dict) else json.loads(block.input)
                try:
                    output = run_tool(self.conn, block.name, args)
                    results.append({
                        "type": "tool_result",
                        "tool_use_id": block.id,
                        "content": json.dumps(output, ensure_ascii=False, default=str),
                    })
                    tool_calls.append({"nome": block.name, "argumentos": args, "ok": True})
                except (ValueError, KeyError, TypeError) as exc:
                    results.append({
                        "type": "tool_result",
                        "tool_use_id": block.id,
                        "content": f"Erro: {exc}",
                        "is_error": True,
                    })
                    tool_calls.append({"nome": block.name, "argumentos": args, "ok": False, "erro": str(exc)})
            # Todos os resultados vão juntos numa única mensagem.
            messages.append({"role": "user", "content": results})

        return {"resposta": "Parei depois de muitas consultas seguidas. Tente reformular a pergunta.",
                "ferramentas": tool_calls}
