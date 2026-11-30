# Caixa

Assistente de finanças pessoais com IA, para uso pessoal e de estudo. Roda no seu computador e
guarda os dados num arquivo SQLite local.

Foi inspirado nas funções que o Pierre (CloudWalk) descreve publicamente: conversar sobre o
próprio dinheiro em vez de usar planilhas, orçamentos e agentes personalizados. É uma
implementação própria, escrita do zero; não usa código, nome nem identidade visual do Pierre.

## O que faz

- **Importa extratos** em OFX (quase todo banco exporta) e CSV (Nubank, Inter, C6 e outros com
  colunas de data, descrição e valor). Importar o mesmo arquivo de novo não duplica nada.
- **Categoriza sozinho** por regras ("IFOOD" → Delivery). Quando você corrige uma categoria, pode
  criar uma regra que vale também para as transações parecidas.
- **Painel do mês**: receitas, despesas, resultado, gastos por categoria, orçamentos e saldo por conta.
- **Conversa com a IA** (Claude): "quanto gastei com delivery este mês?", "em que categoria eu mais
  gastei nos últimos 3 meses?". A IA consulta o banco por ferramentas; os números vêm do SQL,
  não da imaginação do modelo.
- **Agentes personalizados**: você cria um agente com instruções próprias (ex.: "me ajude a gastar
  no máximo R$ 400 por mês com delivery") e escolhe com qual conversar.
- **Nada muda sem você confirmar**: quando a IA quer criar um orçamento, mudar uma categoria ou
  criar uma regra, ela só registra um pedido, e você confirma ou recusa na tela.

## Como rodar

Requer Python 3.10 ou mais novo.

```bash
cd caixa
python -m venv .venv
source .venv/bin/activate        # no Windows: .venv\Scripts\activate
pip install -r requirements.txt
```

Para o chat, defina sua chave da API do Claude (crie em https://platform.claude.com):

```bash
export ANTHROPIC_API_KEY="sua-chave"   # no Windows (PowerShell): $env:ANTHROPIC_API_KEY="sua-chave"
```

Inicie:

```bash
python -m caixa
```

Abra http://127.0.0.1:8000. Para testar sem seus dados, importe os arquivos da pasta `exemplos/`
(o CSV é uma fatura de cartão: marque a opção de cartão).

Variáveis opcionais: `CAIXA_DB` (caminho do banco, padrão `caixa.db`) e `PORT` (padrão 8000).

## Testes

```bash
python -m pytest
```

Os testes do assistente usam um cliente falso, então não gastam créditos da API.

## Estrutura

| Arquivo | O que tem |
|---|---|
| `caixa/importers.py` | Leitura de OFX e CSV, valores no formato brasileiro |
| `caixa/db.py` | Tabelas do SQLite, categorias e regras iniciais |
| `caixa/finance.py` | Categorização, consultas, orçamentos, agentes e ações pendentes |
| `caixa/assistant.py` | Chat com o Claude: ferramentas e o ciclo de chamadas |
| `caixa/app.py` | API web (Starlette) |
| `caixa/static/index.html` | Interface |

## Decisões que vale conhecer

- **Valores em centavos** (inteiros), para não ter erro de arredondamento.
- **Transferências não contam como gasto.** Por padrão só o pagamento de fatura é transferência,
  para não contar o mesmo gasto duas vezes (na fatura do cartão e no extrato da conta). Pix e TED
  ficam fora dessa regra porque muita despesa real é paga por Pix; se você move dinheiro entre
  contas próprias, crie uma regra para "Transferências".
- **Privacidade**: o servidor só escuta em `127.0.0.1`. Quando você usa o chat, as transações
  que a IA consulta são enviadas para a API da Anthropic para gerar a resposta.
- **Modelo**: `claude-opus-5-5`, com raciocínio adaptativo e esforço médio. Para gastar menos,
  troque `MODEL` em `caixa/assistant.py` (por exemplo, por `claude-haiku-5-5`).

## Próximos passos possíveis

- Conexão automática com os bancos via um agregador de Open Finance (Pluggy, Belvo).
- Alertas quando um orçamento passar de 80%.
- Metas de economia com acompanhamento mensal.
- Histórico de conversas salvo no banco (hoje fica só na memória enquanto o servidor roda).
