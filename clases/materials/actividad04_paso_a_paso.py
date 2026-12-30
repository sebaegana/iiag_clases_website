# Actividad 04 / Clase 06 — Extractor del estado de resultados, paso a paso
# Programa de Formación Profesional en Inversiones con IA Generativa
#
# Es el mismo código que se construye en las láminas de la clase 06.
# En Google Colab:
#   1) Suba los dos PDF de LATAM al panel Archivos (ícono de carpeta).
#   2) En la primera celda corra:   !pip install -q pdfplumber
#   3) Copie cada "Paso" en una celda nueva y córrala antes de pasar al siguiente.
#
# Ojo: el paso 5 tiene un error a propósito; se detecta en el paso 7 y se corrige en el 9.

# ===== Paso 0 · Preparar el entorno
# (en Colab, en su propia celda) !pip install -q pdfplumber

import os
for archivo in ["Earning-Release-Q325-SPA.pdf", "Results_-_SPA_2Q2025.pdf"]:
    if os.path.exists(archivo):
        print(archivo, "→ está")
    else:
        print(archivo, "→ NO ESTÁ: súbanlo al panel Archivos")

# ===== Paso 1 · Abrir el PDF y encontrar la página
import pdfplumber

PDF = "Earning-Release-Q325-SPA.pdf"
pdf = pdfplumber.open(PDF)
print("Páginas:", len(pdf.pages))

for i, pagina in enumerate(pdf.pages, start=1):
    if "TOTAL INGRESOS OPERACIONALES" in (pagina.extract_text() or ""):
        print("Aparece en la página", i)

# ===== Paso 2 · Mirar el texto antes de escribir código
PAGINA = 10
texto = pdf.pages[PAGINA - 1].extract_text()
lineas = texto.splitlines()
for linea in lineas[:12]:
    print(linea)

# ===== Paso 3 · Probar lo obvio: `extract_tables()`
for fila in pdf.pages[PAGINA - 1].extract_tables()[1]:
    print(fila)

# ===== Paso 4 · Convertir una cifra en formato chileno
def a_numero(s):
    s = s.strip()
    if s == "—":
        return 0.0
    negativo = s.startswith("(") and s.endswith(")")
    s = s.strip("()").replace(".", "").replace(",", ".")
    return -float(s) if negativo else float(s)

assert a_numero("3.394.451") == 3394451
assert a_numero("(484.673)") == -484673
assert a_numero("—") == 0
assert a_numero("18,5") == 18.5
print("4 pruebas OK")

# ===== Paso 5 · Separar una línea en cuenta y cifras
import re
NUM = r"\(?[\d.]+(?:,\d+)?\)?|—"           # 3.394.451 · (484.673) · —
VAR = r"\(?[\d.,]+%\)?|n\.m"               # 18,5% · (4,7%) · n.m
FILA = re.compile(
    rf"^(?P<cuenta>[A-Za-zÁÉÍÓÚÑáéíóúñ/() ]+?) "
    rf"(?P<reportado>{NUM}) (?P<ajustes>{NUM}) (?P<ajustado>{NUM}) "
    rf"(?P<anterior>{NUM}) (?P<var>{VAR})$"
)
m = FILA.match("Pasajeros 3.394.451 — 3.394.451 2.864.715 18,5%")
print(m.groupdict())

# ===== Paso 6 · Todas las líneas: la primera tabla
import pandas as pd
def extraer(lineas, pagina=PAGINA):
    filas = []
    for linea in lineas:
        m = FILA.match(linea.strip())
        if m:
            filas.append({"cuenta": m["cuenta"].strip(),
                          "reportado": a_numero(m["reportado"]), "ajustes": a_numero(m["ajustes"]),
                          "ajustado": a_numero(m["ajustado"]), "anio_anterior": a_numero(m["anterior"]),
                          "var_reportada": m["var"], "pagina": pagina})
    return pd.DataFrame(filas).set_index("cuenta")

df = extraer(lineas)
print(len(df), "filas")

# ===== Paso 7 · Primer control: la cuadratura
INGRESOS = ["Pasajeros", "Carga", "Otros ingresos, por función"]
presentes = [c for c in INGRESOS if c in df.index]
suma = df.loc[presentes, "reportado"].sum()
total = df.loc["TOTAL INGRESOS OPERACIONALES", "reportado"]
print("Partidas encontradas:", presentes)
print(f"Suma: {suma:,.0f}  Total PDF: {total:,.0f}  Diferencia: {total - suma:,.0f}")

# ===== Paso 8 · Diagnosticar: ¿qué quedó afuera?
for linea in lineas:
    if re.search(r"\d{1,3}\.\d{3}", linea) and not FILA.match(linea.strip()):
        print(linea)

# ===== Paso 9 · Corregir solo lo que falló
FILA = re.compile(
    rf"^(?P<cuenta>[A-Za-zÁÉÍÓÚÑáéíóúñ/(), ]+?) "      # antes: [A-Za-zÁÉÍÓÚÑáéíóúñ/() ]
    rf"(?P<reportado>{NUM}) (?P<ajustes>{NUM}) (?P<ajustado>{NUM}) "
    rf"(?P<anterior>{NUM}) (?P<var>{VAR})$"
)
df = extraer(lineas)
suma = df.loc[INGRESOS, "reportado"].sum()
print(len(df), "filas.", f"Suma: {suma:,.0f}  Total PDF: {total:,.0f}")

# ===== Paso 10a · Controles de estructura
COSTOS = ["Remuneraciones", "Combustibles", "Comisiones", "Depreciación y Amortización",
          "Otros Arriendos y Tasas de Aterrizaje", "Servicio de Pasajeros",
          "Mantenimiento", "Otros costos de operaciones", "Otras ganancias/(pérdidas)"]
TOTALES = ["TOTAL INGRESOS OPERACIONALES", "TOTAL COSTOS OPERACIONALES", "RESULTADO OPERACIONAL"]

def controles_estructura(df):
    errores = []
    if len(df) != 25:
        errores.append(f"Se esperaban 25 filas y hay {len(df)}")
    faltan = [c for c in INGRESOS + COSTOS + TOTALES if c not in df.index]
    if faltan:
        errores.append(f"Faltan filas: {faltan}")
    return errores

print(controles_estructura(df) or "Estructura OK")

# ===== Paso 10b · Controles de cifras
def controles_cifras(df, tol=1.5):
    errores = []
    for col in ["reportado", "ajustado", "anio_anterior"]:
        ing, cos = df[col][INGRESOS].sum(), df[col][COSTOS].sum()
        if abs(ing - df[col]["TOTAL INGRESOS OPERACIONALES"]) > tol:
            errores.append(f"Ingresos no cuadran ({col})")
        if abs(cos - df[col]["TOTAL COSTOS OPERACIONALES"]) > tol:
            errores.append(f"Costos no cuadran ({col})")
        if abs(ing + cos - df[col]["RESULTADO OPERACIONAL"]) > tol:
            errores.append(f"Resultado operacional no cuadra ({col})")
    for cuenta, f in df.iterrows():
        if abs(f.reportado + f.ajustes - f.ajustado) > tol:
            errores.append(f"Reportado + ajustes ≠ ajustado: {cuenta}")
        if f.var_reportada != "n.m" and f.anio_anterior != 0:
            calc = (f.ajustado / f.anio_anterior - 1) * 100
            if abs(calc - a_numero(f.var_reportada.replace("%", ""))) > 0.1:
                errores.append(f"Variación no calza: {cuenta}")
    return errores

def auditar(df):
    return controles_estructura(df) or controles_cifras(df)

print(auditar(df) or "Todos los controles OK")

# ===== Paso 11 · El mismo código, otro reporte
def estado_de_resultados(archivo, pagina=10):
    with pdfplumber.open(archivo) as pdf:
        lineas = pdf.pages[pagina - 1].extract_text().splitlines()
    df = extraer(lineas, pagina)
    errores = auditar(df)
    if errores:
        raise ValueError(f"{archivo}: " + "; ".join(errores))
    return df

df_2t = estado_de_resultados("Results_-_SPA_2Q2025.pdf")
print("2T25:", len(df_2t), "filas, controles OK")
df.to_csv("LATAM_3T25_estado_resultados.csv")
df_2t.to_csv("LATAM_2T25_estado_resultados.csv")

# ===== Paso R3 · Verificar con la tabla auditada
cuentas = ["TOTAL INGRESOS OPERACIONALES", "RESULTADO OPERACIONAL",
           "Propietarios de la controladora"]
print(df_2t.loc[cuentas, ["ajustado", "anio_anterior", "var_reportada"]])
ing = df_2t.loc["TOTAL INGRESOS OPERACIONALES"]
ro = df_2t.loc["RESULTADO OPERACIONAL"]
print(f"Margen: {ro.ajustado / ing.ajustado * 100:.1f}%",
      f"vs {ro.anio_anterior / ing.anio_anterior * 100:.1f}%")
