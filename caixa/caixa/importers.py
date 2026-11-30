"""Leitura de extratos bancários (OFX e CSV) para uma lista de transações normalizadas."""

import csv
import hashlib
import io
import re
import unicodedata
from dataclasses import dataclass
from datetime import date, datetime
from decimal import Decimal, InvalidOperation


@dataclass
class ParsedTransaction:
    date: str           # AAAA-MM-DD
    description: str
    amount_cents: int   # negativo = saída
    source_id: str


def normalize(text: str) -> str:
    """Minúsculo e sem acentos, para comparar descrições."""
    text = unicodedata.normalize("NFKD", text)
    return "".join(c for c in text if not unicodedata.combining(c)).lower().strip()


def _fingerprint(*parts: str) -> str:
    return hashlib.sha256("|".join(parts).encode()).hexdigest()[:24]


def parse_amount(raw: str) -> int:
    """Converte '1.234,56', '-1234.56', 'R$ 12,30' ou '(12,30)' em centavos."""
    s = raw.strip().replace("R$", "").replace(" ", "").replace(" ", "")
    negative = s.startswith("(") and s.endswith(")")
    s = s.strip("()")
    if "," in s and "." in s:
        # O separador que aparece por último é o decimal.
        if s.rfind(",") > s.rfind("."):
            s = s.replace(".", "").replace(",", ".")
        else:
            s = s.replace(",", "")
    elif "," in s:
        s = s.replace(",", ".")
    try:
        value = Decimal(s)
    except InvalidOperation as exc:
        raise ValueError(f"Valor inválido: {raw!r}") from exc
    cents = int((value * 100).quantize(Decimal("1")))
    return -abs(cents) if negative else cents


def parse_date(raw: str) -> str:
    s = raw.strip()
    for fmt in ("%d/%m/%Y", "%Y-%m-%d", "%d-%m-%Y", "%d/%m/%y", "%Y%m%d"):
        try:
            return datetime.strptime(s[:10] if fmt != "%Y%m%d" else s[:8], fmt).date().isoformat()
        except ValueError:
            continue
    raise ValueError(f"Data inválida: {raw!r}")


# ---------------------------------------------------------------- OFX

_OFX_TX = re.compile(r"<STMTTRN>(.*?)(?:</STMTTRN>|(?=<STMTTRN>)|(?=</BANKTRANLIST>))", re.S | re.I)


def _ofx_field(block: str, tag: str) -> str | None:
    # Funciona tanto para OFX 1.x (SGML, sem tag de fechamento) quanto 2.x (XML).
    m = re.search(rf"<{tag}>([^<\r\n]*)", block, re.I)
    return m.group(1).strip() if m else None


def parse_ofx(content: str) -> list[ParsedTransaction]:
    out = []
    for block in _OFX_TX.findall(content):
        posted = _ofx_field(block, "DTPOSTED")
        amount = _ofx_field(block, "TRNAMT")
        if not posted or not amount:
            continue
        desc = _ofx_field(block, "MEMO") or _ofx_field(block, "NAME") or "(sem descrição)"
        d = date(int(posted[0:4]), int(posted[4:6]), int(posted[6:8])).isoformat()
        cents = parse_amount(amount)
        fitid = _ofx_field(block, "FITID")
        source = f"ofx:{fitid}" if fitid else f"ofx:{_fingerprint(d, desc, str(cents))}"
        out.append(ParsedTransaction(d, desc, cents, source))
    return out


# ---------------------------------------------------------------- CSV

_DATE_COLS = {"data", "date", "data lancamento", "data de lancamento", "data da compra"}
_DESC_COLS = {"descricao", "description", "title", "titulo", "historico", "lancamento", "estabelecimento"}
_AMOUNT_COLS = {"valor", "amount", "valor (r$)", "valor r$", "quantia"}
_ID_COLS = {"identificador", "id", "fitid"}


def _find(headers: list[str], options: set[str]) -> int | None:
    for i, h in enumerate(headers):
        if normalize(h) in options:
            return i
    return None


def parse_csv(content: str, card: bool = False) -> list[ParsedTransaction]:
    """Lê CSVs com cabeçalho (ex.: exportações do Nubank, Inter, C6).

    card=True indica fatura de cartão, onde valores positivos são gastos.
    """
    sample = content[:4096]
    try:
        dialect = csv.Sniffer().sniff(sample, delimiters=",;\t")
    except csv.Error:
        dialect = csv.excel
    rows = list(csv.reader(io.StringIO(content), dialect))
    if not rows:
        return []
    headers = rows[0]
    i_date, i_desc, i_amt = _find(headers, _DATE_COLS), _find(headers, _DESC_COLS), _find(headers, _AMOUNT_COLS)
    i_id = _find(headers, _ID_COLS)
    if None in (i_date, i_desc, i_amt):
        raise ValueError(
            "Não encontrei as colunas de data, descrição e valor no cabeçalho: " + ", ".join(headers)
        )

    out = []
    seen: dict[str, int] = {}
    for row in rows[1:]:
        if len(row) <= max(i_date, i_desc, i_amt) or not row[i_amt].strip():
            continue
        d = parse_date(row[i_date])
        desc = row[i_desc].strip()
        cents = parse_amount(row[i_amt])
        if card:
            cents = -cents
        if i_id is not None and row[i_id].strip():
            source = f"csv:{row[i_id].strip()}"
        else:
            base = _fingerprint(d, desc, str(cents))
            # Duas compras idênticas no mesmo dia são transações diferentes.
            seen[base] = seen.get(base, 0) + 1
            source = f"csv:{base}:{seen[base]}"
        out.append(ParsedTransaction(d, desc, cents, source))
    return out


def parse_statement(filename: str, raw: bytes, card: bool = False) -> list[ParsedTransaction]:
    for encoding in ("utf-8-sig", "latin-1"):
        try:
            content = raw.decode(encoding)
            break
        except UnicodeDecodeError:
            continue
    if filename.lower().endswith(".ofx") or "<OFX>" in content.upper():
        return parse_ofx(content)
    return parse_csv(content, card=card)
