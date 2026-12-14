# Fase 1 — Código de construcción de la base analítica

Reproduce `base_analitica_acv_2019_2025.csv` (86.091 episodios, 45 columnas) desde las bases GRD públicas de FONASA 2019–2025 (datosabiertos.fonasa.cl). Python 3 (pandas, numpy, pyarrow, matplotlib, openpyxl) y bash (unar, iconv, awk).

Verificado el 2026-11-03: una nueva corrida reproduce la base entregada en la fase 1 valor por valor. La única diferencia es de formato: la edad se escribe como entero ("57") y no "57.0".

## Orden de ejecución

1. `prep.sh <archivo .zip/.rar> <año>`: descomprime cada base anual, detecta la codificación (UTF-8, UTF-16 o Latin-1) y la convierte a UTF-8, informa las líneas mal formadas y llama a `extraer.py`. Se corre una vez por año, de 2019 a 2025.
2. `extraer.py <archivo.txt> <año>`: lee la base con todas las columnas como texto. Pasa todas las fechas a año-mes-día (2023 en adelante usa día-mes-año), renombra ID_BENEFICIARIO (2024 en adelante) y agrega vacías las columnas que faltan en 2025. Marca 99.10 y 39.74 en los 30 campos de procedimiento. Genera, por año:
   - `i63_<año>.parquet`: egresos con diagnóstico principal I63, todas las columnas.
   - `enlace_<año>.parquet`: todos los egresos, con las columnas mínimas para enlazar traslados.
   - `cortes_<año>.csv`: corte de outlier por GRD (P75 + 1,5·RIC de la estada; D2).
3. `cohorte.py`: aplica los filtros (diagrama de flujo), enlaza los traslados en episodios (D1) y asigna edad (D3–D4), macrozona (D5), Charlson (D6), estada, outlier y la marca de subregistro (D9). Escribe `base_analitica_acv_2019_2025.csv` y `flujo_cohorte.csv`.
4. `validar.py`: genera `validacion_codigos.xlsx` con tres hojas: conteos por hospital y año, señales de valores implausibles y códigos alternativos.
5. `flujo.py`: dibuja `diagrama_flujo_cohorte.png/.pdf` a partir de `flujo_cohorte.csv`.

## Notas
- Las carpetas se definen con las variables de entorno `GRD_RAW` (por defecto `./raw`) y `GRD_WORK` (por defecto `./work`); `validar.py` usa además `GRD_TABLA_MAESTRA`. Ejemplo: `export GRD_RAW=/datos/raw GRD_WORK=/datos/work; ./prep.sh GRD_2019.zip 2019`.
- `validar.py` usa la tabla maestra de hospitales de FONASA (`Tablas_maestras_bases_GRD.xlsx`) para los nombres.
- Las decisiones de diseño (D1–D6 y D9) están descritas en el encabezado de `cohorte.py`.
