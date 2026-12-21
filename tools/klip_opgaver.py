"""Klip hver opgave ud af de gamle eksamenssæt som et billede til siden "Eksamenssæt".

Brug (fra projektmappen):  python -X utf8 tools/klip_opgaver.py [mappe med PDF'er]   (standard: EksamensætOpdelt)

1. Siderne tegnes med Chrome (tools/pdf_sider.mjs).
2. Overskrifterne "Opgave N" findes i PDF'ens tekst (tools/pdf_tekst.py).
3. Hver opgave klippes fra sin overskrift til den næste (eller til "Opgavesættet fortsættes"). En opgave, der
   fortsætter på næste side, sættes sammen til ét billede.
Resultatet er www/opgaver/<sæt>_<n>.png og www/opgaver/opgaver.csv (sæt, opgave, side, fil).
Billederne kommer på GitHub, men PDF'erne gør ikke (*.pdf i .gitignore).
"""
import csv
import os
import re
import subprocess
import sys
import tempfile

import numpy as np
from PIL import Image

sys.path.insert(0, os.path.dirname(__file__))
from pdf_tekst import page_lines  # noqa: E402

SRC = sys.argv[1] if len(sys.argv) > 1 else "EksamensætOpdelt"
OUT = os.path.join("www", "opgaver")
HEAD = re.compile(r"Opgave\s*(\d+)\s*\.?(?!\d)")


def page_box(img, aspect, last=False):
    """Sidens hvide rektangel i skærmbilledet: (venstre, top, højre, bund) i pixels.

    aspect er sidens højde/bredde. Chrome viser også dele af nabosiderne, så der vælges en hvid blok med
    sidens fulde højde: den øverste, eller den nederste for sidste side (her ruller Chrome til bunden).
    """
    a = np.asarray(img.convert("L"))
    white = a > 235
    cols = np.where(white.mean(axis=0) > 0.5)[0]
    l, r = cols[0], cols[-1] + 1
    # Rækkerne måles i sidens venstre margen, hvor der ingen tekst er
    rows = np.where(white[:, l + 5:l + 60].mean(axis=1) > 0.98)[0]
    breaks = np.where(np.diff(rows) > 1)[0]
    starts = np.r_[rows[0], rows[breaks + 1]]
    ends = np.r_[rows[breaks], rows[-1]] + 1
    full = (r - l) * aspect
    blocks = [(t, b) for t, b in zip(starts, ends) if abs((b - t) - full) < 0.02 * full]
    if not blocks:
        raise RuntimeError("Fandt ingen hel side i skærmbilledet")
    t, b = blocks[-1] if last else blocks[0]
    return l, t, r, b


def trim(img, pad=24):
    """Skær hvid kant væk og læg en ens margen på."""
    a = np.asarray(img.convert("L"))
    ink = a < 200
    rows = np.where(ink.any(axis=1))[0]
    cols = np.where(ink.any(axis=0))[0]
    if not len(rows):
        return None
    t, b = max(rows[0] - pad, 0), min(rows[-1] + pad + 1, a.shape[0])
    l, r = max(cols[0] - pad, 0), min(cols[-1] + pad + 1, a.shape[1])
    return img.crop((l, t, r, b))


def stack(parts, gap=30):
    w = max(p.width for p in parts)
    h = sum(p.height for p in parts) + gap * (len(parts) - 1)
    out = Image.new("RGB", (w, h), "white")
    y = 0
    for p in parts:
        out.paste(p, (0, y))
        y += p.height + gap
    return out


def main():
    os.makedirs(OUT, exist_ok=True)
    pdfs = sorted(f for f in os.listdir(SRC) if f.lower().endswith(".pdf"))
    tmp = tempfile.mkdtemp(prefix="sider_")
    all_pages = {f: page_lines(os.path.join(SRC, f)) for f in pdfs}
    args = [a for f in pdfs for a in (os.path.join(SRC, f), str(len(all_pages[f])))]
    subprocess.run(["node", os.path.join("tools", "pdf_sider.mjs"), tmp] + args, check=True)
    rows = []
    for f in pdfs:
        base = f[:-4]
        pages = all_pages[f]
        # Regioner pr. side: start og slut (punkter fra toppen) og hvilken opgave regionen hører til
        regions = []   # (side, opgave, y0, y1)
        current = None
        for pi, (height, lines, _w) in enumerate(pages, 1):
            head_y = next((y for y, x, t in lines if "Introduktion til Sandsynlighedsteori" in t), 40.0)
            foot = [y for y, x, t in lines if "Opgavesættet fortsættes" in t]
            bottom = (foot[0] - 16) if foot else height - 30
            heads = [(y, int(m.group(1))) for y, x, t in lines for m in [HEAD.search(t)] if m and "indeholder" not in t]
            top = head_y + 14
            if current is not None and (not heads or heads[0][0] - top > 20):
                regions.append((pi, current, top, heads[0][0] - 15 if heads else bottom))
            for k, (y, n) in enumerate(heads):
                end = heads[k + 1][0] - 15 if k + 1 < len(heads) else bottom
                regions.append((pi, n, y - 15, end))
                current = n
        imgs = {}
        found = sorted(set(r[1] for r in regions))
        for n in found:
            parts = []
            for pi, nn, y0, y1 in regions:
                if nn != n:
                    continue
                if pi not in imgs:
                    imgs[pi] = Image.open(os.path.join(tmp, f"{base}_s{pi}.png")).convert("RGB")
                img = imgs[pi]
                h_pt, w_pt = pages[pi - 1][0], pages[pi - 1][2]
                l, t, r, b = page_box(img, h_pt / w_pt, last=pi == len(pages))
                s = (b - t) / h_pt
                part = trim(img.crop((l, int(t + y0 * s), r, int(t + y1 * s))))
                if part is not None:
                    parts.append((pi, part))
            if not parts:
                continue
            name = f"{base}_{n}.png"
            stack([p for _, p in parts]).save(os.path.join(OUT, name), optimize=True)
            rows.append([base, n, parts[0][0], name])
        print(f"{base}: opgave {', '.join(map(str, found))}")
    with open(os.path.join(OUT, "opgaver.csv"), "w", newline="", encoding="utf-8") as fh:
        w = csv.writer(fh)
        w.writerow(["saet", "opgave", "side", "fil"])
        w.writerows(rows)
    print(len(rows), "opgaver klippet ud til", OUT)


if __name__ == "__main__":
    main()
