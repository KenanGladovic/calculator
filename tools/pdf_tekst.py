"""Find hvor teksten står på hver side i en PDF fra LaTeX (pdfTeX), uden andre pakker end Pythons egne.

Bruges af tools/klip_opgaver.py til at finde overskrifterne "Opgave N". Giver pr. side en liste af
(y, x, tekst) for hver tekstlinje, hvor y er afstanden fra sidens top i punkter (0 = top).
Læseren forstår kun det, pdfTeX skriver: objekter (også i objektstrømme), FlateDecode, BT/ET, Tf, Td, TD, Tm, T*,
Tj, TJ, ' og cm. Bogstaver i LaTeX' skrifttyper står som ASCII, så "Opgave" kan findes direkte.
"""
import re
import sys
import zlib


def _objects(data):
    """Alle objekter som {nummer: (ordbog-tekst, strøm-bytes eller None)}."""
    objs = {}
    for m in re.finditer(rb"(\d+)\s+(\d+)\s+obj(.*?)endobj", data, re.S):
        num = int(m.group(1))
        body = m.group(3)
        sm = re.search(rb"stream\r?\n", body)
        if sm:
            head = body[:sm.start()]
            raw = body[sm.end():]
            raw = raw[:raw.rfind(b"endstream")]
            if b"/FlateDecode" in head:
                try:
                    raw = zlib.decompress(raw)
                except zlib.error:
                    raw = zlib.decompressobj().decompress(raw)
            objs[num] = (head, raw)
        else:
            objs[num] = (body, None)
    # Objekter gemt i objektstrømme (/Type /ObjStm)
    for num, (head, raw) in list(objs.items()):
        if raw is not None and b"/ObjStm" in head:
            n = int(re.search(rb"/N\s+(\d+)", head).group(1))
            first = int(re.search(rb"/First\s+(\d+)", head).group(1))
            nums = list(map(int, raw[:first].split()))
            pairs = [(nums[2 * i], nums[2 * i + 1]) for i in range(n)]
            for i, (onum, off) in enumerate(pairs):
                end = pairs[i + 1][1] if i + 1 < n else len(raw) - first
                objs.setdefault(onum, (raw[first + off:first + end], None))
    return objs


def _refs(txt, key):
    m = re.search(rb"/" + key + rb"\s*\[(.*?)\]", txt, re.S)
    if m:
        return [int(a) for a in re.findall(rb"(\d+)\s+\d+\s+R", m.group(1))]
    m = re.search(rb"/" + key + rb"\s+(\d+)\s+\d+\s+R", txt)
    return [int(m.group(1))] if m else []


def _pages(objs):
    """Sidernes objekter i rækkefølge (følger /Pages-træet fra /Root)."""
    root = None
    for num, (txt, raw) in objs.items():
        if re.search(rb"/Type\s*/Catalog", txt):
            root = num
    pages_root = _refs(objs[root][0], b"Pages")[0]
    out = []

    def walk(n):
        txt = objs[n][0]
        if re.search(rb"/Type\s*/Pages", txt):
            for k in _refs(txt, b"Kids"):
                walk(k)
        else:
            out.append(n)
    walk(pages_root)
    return out


def _string(tok):
    """En PDF-streng (...) som tekst, med \\-escapes."""
    s = tok[1:-1]
    s = re.sub(rb"\\([0-7]{1,3})", lambda m: bytes([int(m.group(1), 8) & 255]), s)
    s = re.sub(rb"\\(.)", lambda m: {b"n": b"\n", b"r": b"\r", b"t": b"\t"}.get(m.group(1), m.group(1)), s)
    return s.decode("latin-1")


TOKEN = re.compile(rb"\((?:\\.|[^\\)])*\)|\[|\]|/[^\s/\[\]()<>]+|<[0-9A-Fa-f\s]*>|[-+]?\d*\.?\d+|[A-Za-z'\"*]+")


def page_lines(path):
    """Pr. side: (højde i punkter, [(y fra top, x, tekst), ...], bredde i punkter)."""
    data = open(path, "rb").read()
    objs = _objects(data)
    result = []
    for pn in _pages(objs):
        ptxt = objs[pn][0]
        mb = re.search(rb"/MediaBox\s*\[\s*([-\d.\s]+)\]", ptxt)
        box = list(map(float, mb.group(1).split())) if mb else [0, 0, 595.28, 841.89]
        height = box[3] - box[1]
        width = box[2] - box[0]
        content = b"".join(objs[c][1] or b"" for c in _refs(ptxt, b"Contents"))
        pieces = []           # (y, x, tekst)
        stack = []
        ctm = [1, 0, 0, 1, 0, 0]
        tm = [1, 0, 0, 1, 0, 0]
        tlm = [1, 0, 0, 1, 0, 0]
        leading = 0.0
        args = []
        arr = None

        def mul(a, b):
            return [a[0] * b[0] + a[1] * b[2], a[0] * b[1] + a[1] * b[3],
                    a[2] * b[0] + a[3] * b[2], a[2] * b[1] + a[3] * b[3],
                    a[4] * b[0] + a[5] * b[2] + b[4], a[4] * b[1] + a[5] * b[3] + b[5]]

        def emit(text):
            m = mul(tm, ctm)
            pieces.append((height - m[5], m[4], text))

        for tok in TOKEN.findall(content):
            if tok == b"[":
                arr = []
                continue
            if tok == b"]":
                args.append(arr)
                arr = None
                continue
            if tok.startswith(b"("):
                (arr if arr is not None else args).append(_string(tok))
                continue
            if re.fullmatch(rb"[-+]?\d*\.?\d+", tok):
                v = float(tok)
                if arr is not None:
                    arr.append(v)
                else:
                    args.append(v)
                continue
            if tok.startswith(b"/") or tok.startswith(b"<"):
                args.append(tok)
                continue
            op = tok.decode("latin-1")
            try:
                if op == "q":
                    stack.append(ctm[:])
                elif op == "Q" and stack:
                    ctm = stack.pop()
                elif op == "cm" and len(args) >= 6:
                    ctm = mul([float(a) for a in args[-6:]], ctm)
                elif op == "BT":
                    tm = [1, 0, 0, 1, 0, 0]
                    tlm = tm[:]
                elif op in ("Td", "TD") and len(args) >= 2:
                    tx, ty = args[-2], args[-1]
                    if op == "TD":
                        leading = -ty
                    tlm = mul([1, 0, 0, 1, tx, ty], tlm)
                    tm = tlm[:]
                elif op == "Tm" and len(args) >= 6:
                    tlm = [float(a) for a in args[-6:]]
                    tm = tlm[:]
                elif op == "TL" and args:
                    leading = args[-1]
                elif op == "T*":
                    tlm = mul([1, 0, 0, 1, 0, -leading], tlm)
                    tm = tlm[:]
                elif op == "Tj" and args and isinstance(args[-1], str):
                    emit(args[-1])
                elif op == "'" and args and isinstance(args[-1], str):
                    tlm = mul([1, 0, 0, 1, 0, -leading], tlm)
                    tm = tlm[:]
                    emit(args[-1])
                elif op == "TJ" and args and isinstance(args[-1], list):
                    emit("".join(a if isinstance(a, str) else (" " if a < -200 else "") for a in args[-1]))
            except (TypeError, IndexError):
                pass
            args = []
        # Saml stykker på samme linje (y inden for 2 punkter), sorteret fra venstre
        pieces.sort(key=lambda p: (round(p[0]), p[1]))
        lines = []
        for y, x, t in pieces:
            if lines and abs(lines[-1][0] - y) < 2:
                lines[-1][2].append((x, t))
            else:
                lines.append([y, x, [(x, t)]])
        out = []
        for y, x, parts in lines:
            parts.sort()
            out.append((y, parts[0][0], "".join(t for _, t in parts)))
        result.append((height, out, width))
    return result


if __name__ == "__main__":
    for i, (h, lines, w) in enumerate(page_lines(sys.argv[1]), 1):
        print(f"--- side {i} (højde {h:.0f})")
        for y, x, t in lines:
            if len(sys.argv) < 3 or re.search(sys.argv[2], t):
                print(f"{y:7.1f} {x:6.1f}  {t[:90]}")
