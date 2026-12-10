#!/usr/bin/env python3
"""Generate the Compound BOP architecture figure used by the design document."""

from pathlib import Path
from xml.sax.saxutils import escape

WIDTH = 2400
HEIGHT = 1350
OUT_DIR = Path(__file__).resolve().parent / "images"
SVG_PATH = OUT_DIR / "compound-bop-architecture.svg"

STROKE = "#303438"
MUTED = "#60656b"
BLUE = "#dceaf4"
BLUE_LIGHT = "#eef5fa"
ORANGE = "#f3c789"
ORANGE_LIGHT = "#fbecd6"
GREEN = "#bfd9cc"
GREEN_LIGHT = "#e7f1ec"
WHITE = "#ffffff"
PANEL = "#f8fafb"

parts: list[str] = []


def add(s: str) -> None:
    parts.append(s)


def text(x: float, y: float, value: str, *, size: int = 20, anchor: str = "middle",
         weight: str = "normal", style: str = "normal", fill: str = STROKE,
         family: str = "DejaVu Serif, Noto Serif CJK SC, serif", max_width: float | None = None) -> None:
    fit = ""
    if max_width is not None and len(value) * size * 0.68 > max_width:
        fit = f' textLength="{max_width}" lengthAdjust="spacingAndGlyphs"'
    add(
        f'<text x="{x}" y="{y}" text-anchor="{anchor}" font-family="{family}" '
        f'font-size="{size}" font-weight="{weight}" font-style="{style}" fill="{fill}"{fit}>{escape(value)}</text>'
    )


def multiline(x: float, y: float, lines: list[str], *, size: int = 19, gap: int = 24,
              anchor: str = "middle", weight: str = "normal", style: str = "normal",
              max_width: float | None = None) -> None:
    for i, line in enumerate(lines):
        text(x, y + i * gap, line, size=size, anchor=anchor, weight=weight, style=style, max_width=max_width)


def rect(x: float, y: float, w: float, h: float, *, fill: str = WHITE, rx: int = 12,
         stroke: str = STROKE, width: float = 1.8) -> None:
    add(f'<rect x="{x}" y="{y}" width="{w}" height="{h}" rx="{rx}" fill="{fill}" stroke="{stroke}" stroke-width="{width}"/>')


def line(x1: float, y1: float, x2: float, y2: float, *, dashed: bool = False,
         arrow: bool = True, width: float = 1.8, stroke: str = STROKE) -> None:
    dash = ' stroke-dasharray="7 6"' if dashed else ""
    marker = ' marker-end="url(#arrow)"' if arrow else ""
    add(f'<path d="M{x1},{y1} L{x2},{y2}" fill="none" stroke="{stroke}" stroke-width="{width}"{dash}{marker}/>')


def path(d: str, *, dashed: bool = False, arrow: bool = True, width: float = 1.8,
         stroke: str = STROKE) -> None:
    dash = ' stroke-dasharray="7 6"' if dashed else ""
    marker = ' marker-end="url(#arrow)"' if arrow else ""
    add(f'<path d="{d}" fill="none" stroke="{stroke}" stroke-width="{width}" stroke-linejoin="round"{dash}{marker}/>')


def box(x: float, y: float, w: float, h: float, label: str, *, fill: str = BLUE_LIGHT,
        size: int = 21, weight: str = "bold") -> None:
    rect(x, y, w, h, fill=fill)
    lines = label.split("\n")
    start = y + h / 2 - (len(lines) - 1) * 12 + 7
    gap = min(25, max(19, h / max(1, len(lines))))
    multiline(x + w / 2, start, lines, size=size, gap=gap, weight=weight, max_width=w - 26)


def table(x: float, y: float, w: float, row_heights: list[float], columns: list[float],
          header: str, header_fill: str, cells: list[list[str]], *, cell_fills: dict[tuple[int, int], str] | None = None,
          header_size: int = 21, cell_size: int = 18) -> None:
    h = sum(row_heights)
    rect(x, y, w, h, fill=WHITE, rx=11)
    add(f'<path d="M{x},{y + row_heights[0]} H{x + w}" stroke="{STROKE}" stroke-width="1.4"/>')
    add(
        f'<path d="M{x + 11},{y} H{x + w - 11} Q{x + w},{y} {x + w},{y + 11} '
        f'V{y + row_heights[0]} H{x} V{y + 11} Q{x},{y} {x + 11},{y} Z" fill="{header_fill}"/>'
    )
    text(x + w / 2, y + row_heights[0] * 0.68, header, size=header_size, weight="bold", style="italic", max_width=w - 18)
    row_y = y + row_heights[0]
    for r in range(1, len(row_heights)):
        if cell_fills:
            cx = x
            for c, cw in enumerate(columns):
                fill = cell_fills.get((r - 1, c))
                if fill:
                    add(f'<rect x="{cx}" y="{row_y}" width="{cw}" height="{row_heights[r]}" fill="{fill}"/>')
                cx += cw
        if r < len(row_heights) - 1:
            add(f'<path d="M{x},{row_y + row_heights[r]} H{x + w}" stroke="{STROKE}" stroke-width="1.15"/>')
        row_y += row_heights[r]
    cx = x
    for cw in columns[:-1]:
        cx += cw
        add(f'<path d="M{cx},{y + row_heights[0]} V{y + h}" stroke="{STROKE}" stroke-width="1.15"/>')
    row_y = y + row_heights[0]
    for r, row in enumerate(cells):
        cy = row_y + row_heights[r + 1] * 0.67
        cx = x
        for c, value in enumerate(row):
            text(cx + columns[c] / 2, cy, value, size=cell_size, max_width=columns[c] - 10)
            cx += columns[c]
        row_y += row_heights[r + 1]
    add(f'<rect x="{x}" y="{y}" width="{w}" height="{h}" rx="11" fill="none" stroke="{STROKE}" stroke-width="1.8"/>')


add(f'''<svg xmlns="http://www.w3.org/2000/svg" width="{WIDTH}" height="{HEIGHT}" viewBox="0 0 {WIDTH} {HEIGHT}" role="img" aria-labelledby="title desc">
<title id="title">Compound BOP architecture</title>
<desc id="desc">Shared Teacher candidate search on the left and differentiated Student candidate evaluation, second chance selection, and request issue on the right.</desc>
<defs>
  <marker id="arrow" viewBox="0 0 10 10" refX="9" refY="5" markerWidth="8" markerHeight="8" orient="auto-start-reverse">
    <path d="M 0 1 L 9 5 L 0 9 z" fill="{STROKE}"/>
  </marker>
  <style>
    text {{ dominant-baseline: alphabetic; }}
  </style>
</defs>
<rect width="{WIDTH}" height="{HEIGHT}" fill="white"/>
''')

# Two large panels keep the Teacher and Student paths separate from the decision logic.
add(f'<rect x="40" y="130" width="700" height="980" rx="18" fill="{PANEL}" stroke="#d6dadd" stroke-width="1.2"/>')
add(f'<rect x="760" y="130" width="800" height="980" rx="18" fill="{PANEL}" stroke="#d6dadd" stroke-width="1.2"/>')
add(f'<rect x="1580" y="130" width="780" height="980" rx="18" fill="{PANEL}" stroke="#d6dadd" stroke-width="1.2"/>')

# Training address enters Teacher and Student. The selected-offset request path is shown below.
text(58, 58, "Training access X", size=24, anchor="start", weight="bold")
line(50, 88, 1548, 88, arrow=True, width=2.0)

# Shared Teacher candidate search.
table(85, 280, 315, [40, 44, 44], [157.5, 157.5], "Offset-score table", BLUE,
      [["Offset", "Score"], ["dⱼ", "sⱼ"]], header_size=20, cell_size=19)
box(465, 330, 190, 68, "X − dⱼ", fill=BLUE_LIGHT, size=24)
table(85, 700, 315, [40, 44, 44], [170, 145], "Shared Delay Queue", ORANGE,
      [["Base address", "Ready time"], ["Xₖ", "tₖ + 300"]], header_size=20, cell_size=18)
table(455, 700, 250, [40, 56], [250], "RR table · 4 banks", GREEN,
      [["Address tag · Tag(Xₘ)"]], header_size=19, cell_size=17)
path("M65,88 V766 H85", arrow=True)
text(76, 602, "accepted X", size=17, anchor="start", style="italic")
path("M550,88 V330", arrow=True)
text(565, 220, "X", size=18, anchor="start", style="italic")
line(400, 364, 465, 364)
text(432, 346, "dⱼ", size=18, style="italic")
path("M560,398 V700", arrow=True)
text(575, 555, "query X − dⱼ", size=17, anchor="start", style="italic")
line(400, 766, 455, 766)
text(428, 748, "ready", size=17, style="italic")
path("M580,700 V455 H315 V412", arrow=True)
text(430, 438, "RR match updates score", size=17, style="italic")

# Completed Teacher phases update the candidate pool. The fallback remains available to primary selection.
path("M400,300 H715 V390 H1020 V420", dashed=True, arrow=True)
text(780, 378, "V/P phase winners", size=16, style="italic")
path("M400,280 H700 V1080 H1570 V340 H1620", dashed=True, arrow=True)
text(475, 1058, "Teacher fallback", size=17, anchor="start", style="italic")

# Candidate pool stores the best offsets from both domains.
table(845, 420, 650, [42, 42, 42], [100, 130, 145, 125, 150], "Candidate pool · V2 / P6", ORANGE,
      [["Domain", "Offset", "Coverage", "Conf.", "Last cov."], ["V / P", "dᵢ", "C(i)", "confᵢ", "prevᵢ"]],
      cell_fills={(1, 0): ORANGE_LIGHT}, header_size=21, cell_size=17)

# P uses the current access. V uses the address released by the DelayQueue.
box(850, 635, 220, 78, "P prediction\nX + dP", fill=BLUE_LIGHT, size=20)
box(850, 850, 220, 78, "V prediction\nXd + dV", fill=BLUE_LIGHT, size=20)
path("M810,88 V675 H850", arrow=True)
text(820, 650, "P immediate", size=16, anchor="start", style="italic")
path("M242,832 V890 H850", arrow=True)
text(500, 875, "V after DelayQueue", size=16, anchor="start", style="italic")
path("M990,546 V610 H960 V635", arrow=True)
text(1008, 590, "P offset", size=16, anchor="start", style="italic")
path("M1450,546 H1548 V830 H960 V850", arrow=True)
text(1515, 812, "V offset", size=15, anchor="end", style="italic")

# FilterTable records each prediction and compares it with the current demand query.
box(1110, 640, 185, 60, "Hash(X + dP)", fill=BLUE, size=18)
box(1110, 855, 185, 60, "Hash(Xd + dV)", fill=BLUE, size=18)
line(1070, 674, 1110, 674)
line(1070, 889, 1110, 889)
table(1320, 620, 220, [42, 42, 42, 42], [110, 110], "FilterTable", GREEN,
      [["V/P slots", "2048 bits"], ["predict", "bitmap"], ["query", "hit vector"]],
      header_size=19, cell_size=16)
line(1295, 674, 1320, 710)
line(1295, 889, 1320, 785)
path("M1548,88 V710 H1540", arrow=True)
text(1515, 590, "demand X", size=15, anchor="end", style="italic")
box(1110, 980, 430, 76, "Coverage counts\nC(i) · directed marginal M(j | i)", fill=GREEN_LIGHT, size=19)
line(1430, 872, 1430, 980)
text(1445, 950, "update hits", size=16, anchor="start", style="italic")
path("M1540,1018 H1560 V215 H1595", dashed=True, arrow=True)
text(1548, 970, "C and M", size=16, anchor="end", style="italic")

# Offset selection is shown as three explicit decisions in the order used by the RTL.
box(1620, 170, 680, 175, "1  PRIMARY\nChoose slot i with the highest C(i).\nIf C(i)/N ≥ 33%, offset i is primary.\nOtherwise, use the Teacher fallback.", fill=BLUE, size=18)
box(1620, 400, 680, 145, "2  EXTRA\nP primary → choose the V offset j with max M(j | i).\nV primary → choose the P offset j with max M(j | i).\nIssue only when M(j | i)/N ≥ 3%.", fill=ORANGE_LIGHT, size=17)
box(1620, 600, 680, 230, "3  SECOND CHANCE\nWhen P is primary, test Vbest:\nC(Vbest)/N ≥ 33% AND M(Vbest | P)/N < 3%?\nYes → Vbest primary; old P becomes extra.\nIssue old P only if M(P | Vbest)/N ≥ 3%.\nNo → keep the step 1–2 selection.", fill=GREEN_LIGHT, size=17)
line(1960, 345, 1960, 400, arrow=True)
text(1980, 378, "selected primary", size=16, anchor="start", style="italic")
line(1960, 545, 1960, 600, arrow=True)
text(1980, 578, "default primary + extra", size=16, anchor="start", style="italic")
path("M1560,300 H1600 V255 H1620", dashed=True, arrow=True)
path("M1560,465 H1620", dashed=True, arrow=True)
path("M1560,710 H1620", dashed=True, arrow=True)

# Only the selected offsets that pass the per-domain confidence gate reach the request path.
box(1620, 885, 190, 80, "Issue gate\nconf < 14", fill=BLUE_LIGHT, size=18)
box(1845, 885, 210, 80, "X + selected\noffset(s)", fill=BLUE, size=18)
box(2090, 885, 205, 80, "Request buffers\nTLB · PMP", fill=BLUE_LIGHT, size=18)
line(1810, 925, 1845, 925)
line(2055, 925, 2090, 925)
path("M1960,830 V860 H1715 V885", arrow=True)
text(1830, 852, "selected offsets", size=15, anchor="middle", style="italic")
line(2295, 925, 2350, 925)
text(2350, 870, "Prefetches", size=16, anchor="end", style="italic")

# Captions and line-style legend.
text(390, 1150, "(a) Shared Teacher candidate search", size=22, weight="bold")
text(1155, 1150, "(b) Differentiated V/P Student training", size=22, weight="bold")
text(1965, 1150, "(c) Primary, extra and secondChance", size=22, weight="bold")
line(85, 1215, 150, 1215, arrow=True)
text(164, 1222, "per-access operations", size=18, anchor="start")
path("M440,1215 H505", dashed=True, arrow=True)
text(520, 1222, "phase-end updates", size=18, anchor="start")
text(1550, 1222, "P records immediately · V records after DelayQueue", size=18, style="italic", fill=MUTED)

add("</svg>\n")
OUT_DIR.mkdir(parents=True, exist_ok=True)
SVG_PATH.write_text("".join(parts), encoding="utf-8")
print(SVG_PATH)
