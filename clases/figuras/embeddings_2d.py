"""Calcula embeddings reales de frases financieras y los proyecta a 2D con UMAP.

Salida para fig_embeddings-frases.tex:
  datos/emb_frases.csv  coordenadas, categoría y etiqueta
  datos/emb_frases.dat  lo mismo, separado por ";" y con etiquetas escapadas para LaTeX

Uso: python embeddings_2d.py
Requiere: sentence-transformers, umap-learn (y numpy).
El mapa de términos sueltos (fig_embeddings-terminos.tex) es ilustrativo y no usa este script.
"""
import csv
import pathlib

import umap
from sentence_transformers import SentenceTransformer

MODELO = "sentence-transformers/paraphrase-multilingual-mpnet-base-v2"
PREFIJO = ""  # los modelos e5 necesitarían "query: "
aqui = pathlib.Path(__file__).resolve().parent
(aqui / "datos").mkdir(exist_ok=True)

# (categoría, etiqueta corta para el gráfico, frase completa que se convierte en embedding)
FRASES = [
    ("rentabilidad", "Margen EBITDA +4 pp", "El margen EBITDA se expandió cuatro puntos porcentuales"),
    ("rentabilidad", "Rentabilidad operacional mejora", "La rentabilidad operacional mejoró frente al año anterior"),
    ("rentabilidad", "Utilidad neta +25%", "La utilidad neta creció 25% interanual"),
    ("rentabilidad", "Márgenes se comprimen", "Los márgenes se comprimieron por mayores costos"),
    ("rentabilidad", "Pérdida en el trimestre", "La compañía reportó pérdidas en el trimestre"),
    ("deuda", "Apalancamiento baja a 1,5x", "El apalancamiento neto bajó a 1,5 veces"),
    ("deuda", "Refinanciamiento de bonos", "La empresa refinanció sus bonos a mayor plazo"),
    ("deuda", "Deuda neta aumenta", "La deuda financiera neta aumentó"),
    ("deuda", "Mejora del rating", "La clasificadora mejoró el rating crediticio de la compañía"),
    ("deuda", "Prepago de crédito", "Se pagó anticipadamente un crédito bancario"),
    ("accionista", "Dividendo extraordinario", "El directorio aprobó un dividendo extraordinario"),
    ("accionista", "Recompra de acciones", "La compañía anunció un programa de recompra de acciones"),
    ("accionista", "Cancelación de acciones", "Se cancelaron las acciones mantenidas en tesorería"),
    ("accionista", "Reparto del 30%", "Se repartirá como dividendo el 30% de la utilidad"),
    ("accionista", "Aumento de capital", "Los accionistas aprobaron un aumento de capital"),
    ("operacion", "Capacidad +9%", "La capacidad consolidada aumentó 9%"),
    ("operacion", "Ocupación 85%", "El factor de ocupación de los vuelos llegó a 85%"),
    ("operacion", "Seis rutas nuevas", "Se lanzaron seis nuevas rutas domésticas"),
    ("operacion", "Compra de 24 aviones", "La aerolínea compró 24 aviones nuevos"),
    ("operacion", "Más pasajeros en Brasil", "El tráfico de pasajeros creció en Brasil"),
    ("macro", "Sube la TPM", "El banco central subió la tasa de política monetaria"),
    ("macro", "Inflación se modera", "La inflación anual se moderó"),
    ("macro", "Dólar se aprecia", "El dólar se apreció frente al real brasileño"),
    ("macro", "Sube el petróleo", "El precio del petróleo subió"),
    ("macro", "PIB bajo lo esperado", "La economía chilena creció menos de lo esperado"),
    ("otro", "Partido empatado", "El partido de fútbol terminó empatado"),
    ("otro", "Receta de pan", "Receta para preparar pan amasado"),
    ("otro", "Lluvia en Santiago", "Mañana lloverá en Santiago"),
]


def escalar(xy):
    """Lleva las coordenadas a [0, 10] para que el gráfico no dependa de la escala."""
    mn, mx = xy.min(axis=0), xy.max(axis=0)
    return (xy - mn) / (mx - mn) * 10


modelo = SentenceTransformer(MODELO)
emb = modelo.encode([PREFIJO + f for _, _, f in FRASES], normalize_embeddings=True)
red = umap.UMAP(n_neighbors=4, min_dist=0.5, metric="cosine", random_state=42)
xy = escalar(red.fit_transform(emb))
filas = [(f"{a:.3f}", f"{b:.3f}", c, e) for (a, b), (c, e, _) in zip(xy, FRASES)]

with open(aqui / "datos" / "emb_frases.csv", "w", newline="", encoding="utf-8") as f:
    w = csv.writer(f)
    w.writerow(["x", "y", "categoria", "etiqueta"])
    w.writerows(filas)

with open(aqui / "datos" / "emb_frases.dat", "w", encoding="utf-8") as f:
    f.write("x;y;categoria;etiqueta\n")
    for x, y, c, e in filas:
        f.write(f"{x};{y};{c};{e.replace('%', '\\%')}\n")

print("modelo:", MODELO, "| dimensiones del embedding:", emb.shape[1])
print("ok datos/emb_frases.csv y datos/emb_frases.dat")
