"""Demo de RAG (solo la parte de recuperación) sobre los reportes 2T25 y 3T25 de LATAM.

1. Extrae el texto de cada página con pdftotext (poppler).
2. Lo corta en fragmentos de 800 caracteres con 100 de traslape, como el
   Character Text Splitter de n8n.
3. Calcula embeddings con un modelo abierto y busca los fragmentos más
   parecidos a cada pregunta (similitud coseno).
4. Proyecta fragmentos y preguntas a 2D con UMAP para el gráfico.

Salidas en datos/:
  rag_resultados.csv   top 5 por pregunta: puntaje, reporte, página y texto
  rag_mapa.dat         coordenadas 2D de fragmentos y preguntas (para pgfplots)

Uso: python rag_demo.py
Requiere: sentence-transformers, umap-learn, numpy y pdftotext en el PATH.
"""
import csv
import pathlib
import subprocess

import numpy as np
import umap
from sentence_transformers import SentenceTransformer

MODELO = "BAAI/bge-m3"  # multilingüe, acepta textos largos (hasta 8.192 tokens)
TAM, TRASLAPE = 800, 100
aqui = pathlib.Path(__file__).resolve().parent
materiales = aqui.parent / "materials"
REPORTES = {
    "2T25": materiales / "Results_-_SPA_2Q2025.pdf",
    "3T25": materiales / "Earning-Release-Q325-SPA.pdf",
}
PREGUNTAS = {
    "P1": "¿Cuál fue el margen EBITDAR ajustado del tercer trimestre de 2025?",
    "P2": "¿Cuánto dinero distribuyó LATAM a sus accionistas?",
    "P3": "¿Cuál será el EBITDAR del cuarto trimestre de 2025?",
}
# Texto que contiene la respuesta correcta (P3 no tiene respuesta en los reportes)
RESPUESTA = {"P1": "29,8%", "P2": "US$445 millones"}


def paginas(pdf):
    n = int(next(l.split()[-1] for l in subprocess.run(
        ["pdfinfo", str(pdf)], capture_output=True, text=True, encoding="latin-1").stdout.splitlines()
        if l.startswith("Pages:")))
    for p in range(1, n + 1):
        t = subprocess.run(["pdftotext", "-enc", "UTF-8", "-f", str(p), "-l", str(p), str(pdf), "-"],
                           capture_output=True, text=True, encoding="utf-8").stdout
        yield p, " ".join(t.split())


def fragmentos():
    for rep, pdf in REPORTES.items():
        for p, texto in paginas(pdf):
            for i in range(0, max(len(texto) - TRASLAPE, 1), TAM - TRASLAPE):
                trozo = texto[i:i + TAM]
                if len(trozo) > 80:
                    yield rep, p, trozo


frag = list(fragmentos())
modelo = SentenceTransformer(MODELO)
E = modelo.encode([t for _, _, t in frag], normalize_embeddings=True, batch_size=8)
Q = modelo.encode(list(PREGUNTAS.values()), normalize_embeddings=True)
sim = Q @ E.T  # similitud coseno (los vectores ya están normalizados)

(aqui / "datos").mkdir(exist_ok=True)
with open(aqui / "datos" / "rag_resultados.csv", "w", newline="", encoding="utf-8") as f:
    w = csv.writer(f)
    w.writerow(["pregunta", "rank", "similitud", "reporte", "pagina", "texto"])
    for qi, q in enumerate(PREGUNTAS):
        for r, j in enumerate(np.argsort(-sim[qi])[:5], 1):
            rep, p, t = frag[j]
            w.writerow([q, r, f"{sim[qi, j]:.3f}", rep, p, t])

# Mapa 2D: fragmentos y preguntas en el mismo espacio
xy = umap.UMAP(n_neighbors=10, min_dist=0.3, metric="cosine", random_state=42).fit_transform(np.vstack([E, Q]))
xy = (xy - xy.min(0)) / (xy.max(0) - xy.min(0)) * 10
top1 = set(np.argsort(-sim[0])[:3])
with open(aqui / "datos" / "rag_mapa.dat", "w", encoding="utf-8") as f:
    f.write("x;y;tipo;etiqueta\n")
    for j, (rep, p, _) in enumerate(frag):
        tipo = f"top{rep}" if j in top1 else rep
        f.write(f"{xy[j, 0]:.3f};{xy[j, 1]:.3f};{tipo};{rep} p.{p if j in top1 else ''}\n")
    for k, q in enumerate(PREGUNTAS):
        x, y = xy[len(frag) + k]
        f.write(f"{x:.3f};{y:.3f};pregunta;{q}\n")

print(f"modelo {MODELO}: {len(frag)} fragmentos, {E.shape[1]} dimensiones")
for qi, (q, texto) in enumerate(PREGUNTAS.items()):
    print(f"\n{q}: {texto}")
    for j in np.argsort(-sim[qi])[:3]:
        rep, p, t = frag[j]
        print(f"  {sim[qi, j]:.3f}  {rep} p.{p}  {t[:150]}")
    if q in RESPUESTA:
        orden = list(np.argsort(-sim[qi]))
        j = next(j for j in orden if RESPUESTA[q] in frag[j][2])
        print(f"  -> el fragmento con '{RESPUESTA[q]}' ({frag[j][0]} p.{frag[j][1]}) quedó en el lugar "
              f"{orden.index(j) + 1} de {len(frag)}, similitud {sim[qi, j]:.3f}")
