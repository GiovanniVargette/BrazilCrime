"""Logo hexagonal do BrazilCrime.

Mapa das UFs (geobr, 2020) colorido pela taxa de mortes violentas intencionais
por 100 mil habitantes em 2025 (Sinesp VDE, população do IBGE), em quatro
classes pelos quartis. O texto vira contorno (fonte Adwaita Sans, peso 700),
para o SVG não depender da fonte instalada.

Uso: python logo.py <ufs.gpkg> <mvi_2025.csv> <fonte.ttf> <saida.svg>

Como refazer (a partir de data-raw/logo):

  # taxas por UF (em R, na raiz do pacote):
  #   m <- get_sinesp_vde_mvi(year = 2025, granularity = "year", pop_source = "ibge")
  #   write.csv(m[, c("uf", "ano", "populacao", "taxa_100mil")], "data-raw/logo/mvi_2025.csv", row.names = FALSE)
  uv run --no-project --with geobr --with geopandas --with "duckdb<1.4" python -c \
    "import geobr; geobr.read_state(year=2020, simplified=True).to_file('ufs_2020.gpkg')"
  uv run --no-project --with geopandas --with fonttools python logo.py \
    ufs_2020.gpkg mvi_2025.csv AdwaitaSans-Regular.ttf logo.svg
  rsvg-convert -h 600 logo.svg -o ../../man/figures/logo.png

O geobr em Python não funciona com duckdb 1.4 ou mais novo, daí o "duckdb<1.4".
"""
import sys

import geopandas as gpd
import pandas as pd
from fontTools.pens.svgPathPen import SVGPathPen
from fontTools.pens.transformPen import TransformPen
from fontTools.ttLib import TTFont
from fontTools.varLib.instancer import instantiateVariableFont

ufs_path, mvi_path, fonte_path, saida = sys.argv[1:5]

COR = {
    "fundo": "#F5EFE6",
    "borda": "#6B1520",
    "texto": "#6B1520",
    "classes": ["#4F667D", "#D5AB5E", "#C8643B", "#7D1D2B"],
}

W, H = 1732, 2000  # hexágono de raio 1000, com a ponta para cima
CX, CY = W / 2, H / 2


def hexagono(r):
    import math
    pts = []
    for k in range(6):
        a = math.radians(90 + 60 * k)
        pts.append(f"{CX + r * math.cos(a):.1f},{CY - r * math.sin(a):.1f}")
    return " ".join(pts)


# Mapa ---------------------------------------------------------------------
ufs = gpd.read_file(ufs_path).to_crs(5880)
# Tira ilhas oceânicas (Fernando de Noronha, Trindade), que viram pontos soltos.
from shapely.geometry import MultiPolygon
ufs["geometry"] = ufs.geometry.apply(
    lambda g: MultiPolygon([p for p in getattr(g, "geoms", [g]) if p.area > 3e8])
)
ufs["geometry"] = ufs.geometry.simplify(6000, preserve_topology=True)
mvi = pd.read_csv(mvi_path)
ufs = ufs.merge(mvi, left_on="abbrev_state", right_on="uf")
ufs["classe"] = pd.qcut(ufs["taxa_100mil"], 4, labels=False)

xmin, ymin, xmax, ymax = ufs.total_bounds
altura_mapa = 1030  # em unidades do SVG
esc = altura_mapa / (ymax - ymin)
cx_mapa, topo_mapa = CX + 10, 760  # centro horizontal e topo do mapa


def ponto(x, y):
    return (cx_mapa + (x - (xmin + xmax) / 2) * esc, topo_mapa + (ymax - y) * esc)


def caminho(geom):
    partes = []
    polys = geom.geoms if geom.geom_type == "MultiPolygon" else [geom]
    for p in polys:
        for anel in [p.exterior, *p.interiors]:
            xy = [ponto(x, y) for x, y in anel.coords]
            partes.append("M" + "L".join(f"{x:.1f},{y:.1f}" for x, y in xy) + "Z")
    return "".join(partes)


paths_mapa = "\n".join(
    f'    <path d="{caminho(r.geometry)}" fill="{COR["classes"][r.classe]}"/>'
    for r in ufs.itertuples()
)

# Texto em contorno --------------------------------------------------------
fonte = TTFont(fonte_path)
if "fvar" in fonte:
    fonte = instantiateVariableFont(fonte, {"wght": 700})
glyphs = fonte.getGlyphSet()
cmap = fonte.getBestCmap()
upm = fonte["head"].unitsPerEm
texto = "BrazilCrime"
tam = 200  # altura do em, em unidades do SVG
s = tam / upm
largura = sum(glyphs[cmap[ord(c)]].width for c in texto) * s
x0, base = CX - largura / 2, 610
paths_texto = []
x = x0
for c in texto:
    g = glyphs[cmap[ord(c)]]
    pen = SVGPathPen(glyphs)
    g.draw(TransformPen(pen, (s, 0, 0, -s, x, base)))
    paths_texto.append(pen.getCommands())
    x += g.width * s

# Barra tricolor -----------------------------------------------------------
bx0, bx1, by = CX - 520, CX + 520, 655
terco = (bx1 - bx0) / 3
barra = "".join(
    f'<rect x="{bx0 + i * terco:.1f}" y="{by}" width="{terco:.1f}" height="14" fill="{c}"/>'
    for i, c in enumerate([COR["classes"][0], COR["classes"][1], COR["classes"][3]])
)

svg = f"""<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 {W} {H}" width="{W}" height="{H}">
  <polygon points="{hexagono(1000)}" fill="{COR["borda"]}"/>
  <polygon points="{hexagono(930)}" fill="{COR["fundo"]}"/>
  <path d="{''.join(paths_texto)}" fill="{COR["texto"]}"/>
  {barra}
  <g stroke="{COR["fundo"]}" stroke-width="3.5" stroke-linejoin="round">
{paths_mapa}
  </g>
</svg>
"""
open(saida, "w").write(svg)
print("largura do texto:", round(largura), "| mapa:", round((xmax - xmin) * esc), "x", altura_mapa)
