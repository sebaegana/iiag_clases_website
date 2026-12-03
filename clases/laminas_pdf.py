"""Genera un PDF con una lámina por página a partir del HTML de revealjs.

Uso: python laminas_pdf.py 202611_diapo01_decision-a-caso-de-uso-ia [otra ...]
Requiere playwright y Microsoft Edge. Deja <nombre>_laminas.pdf junto al HTML.
"""
import pathlib
import sys

from playwright.sync_api import sync_playwright

aqui = pathlib.Path(__file__).resolve().parent
with sync_playwright() as p:
    nav = p.chromium.launch(channel="msedge")
    for nombre in sys.argv[1:]:
        html = aqui / f"{nombre}.html"
        pagina = nav.new_page(viewport={"width": 1050, "height": 700})
        pagina.goto(html.as_uri() + "?print-pdf")
        pagina.wait_for_function("window.Reveal && Reveal.isReady()")
        pagina.wait_for_timeout(1500)
        salida = aqui / f"{nombre}_laminas.pdf"
        pagina.pdf(path=str(salida), width="1050px", height="700px",
                   print_background=True, prefer_css_page_size=True)
        pagina.close()
        print("ok", salida.name)
    nav.close()
