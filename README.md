# Acceso a reperfusión en el ataque cerebrovascular isquémico según territorio, Chile 2019–2025

Código, material suplementario y tablas agregadas del estudio sobre trombólisis y trombectomía en el ACV isquémico en la red pública chilena (hospitales públicos GRD), según macrozona y servicio de salud de residencia. Datos: bases GRD de FONASA 2019–2025.

> Estado: borrador. Cuando el artículo se publique se agregará la referencia completa y el DOI de Zenodo.

## Qué contiene

| Carpeta | Contenido |
|---|---|
| `codigo/01_construccion_base/` | Construcción de la base analítica por episodio desde las bases GRD públicas (extracción, cohorte, validación, diagrama de flujo). |
| `codigo/02_analisis_principal/` | Análisis principal: proporciones anuales, tendencia (Poisson) y regresión logística multinivel. |
| `codigo/03_analisis_complementario/` | Análisis complementarios (trombectomía multinivel, trombólisis total, brecha, cohorte cerrada, macrorregiones, hospitales, cobertura DEIS). |
| `codigo/04_revision_pares/` | Recálculos y figuras de la revisión: OR mediana, Tabla 3, Figuras 1 y 2, egresos I64–I66. Ver `EJECUTAR.txt`. |
| `suplemento/` | Material suplementario (Word y PDF) y sus tablas S1–S22 en CSV (`tablas_csv/`). |
| `tablas_agregadas/` | Tablas del artículo derivadas del análisis (Tabla 3 y OR medianas), en CSV. |
| `cifras/` | Cifras agregadas que respaldan el texto, con los controles de las figuras. |
| `figuras/` | Figuras 1 y 2 (TIFF 600 ppi, PDF, PNG). |

## Qué no contiene

La base analítica por episodio (86.091 episodios) **no se deposita**. Incluye el identificador seudonimizado del paciente, la fecha de nacimiento o edad, el sexo, la comuna y fechas de ingreso y alta, y combinarlos podría permitir reidentificar. Tampoco se redistribuyen las bases originales. Todos los resultados del artículo pueden reproducirse descargando las bases públicas y ejecutando el código.

## Fuentes de datos (públicas)

- Bases GRD de FONASA 2019–2025: https://datosabiertos.fonasa.cl
- Egresos hospitalarios (DEIS, Ministerio de Salud): https://deis.minsal.cl, sección Datos abiertos.

## Cómo reproducir

1. Descargar las bases GRD anuales 2019–2025.
2. Construir la base analítica con `codigo/01_construccion_base/` (orden en `LEEME.md` de esa carpeta).
3. Ejecutar el análisis principal y los complementarios con `Rscript` en un locale UTF-8, por ejemplo `LANG=C.UTF-8 Rscript analisis_fase2.R <base.csv> <salida>`.
4. Ejecutar `codigo/04_revision_pares/` según `EJECUTAR.txt`.

Los scripts tienen rutas fijas al inicio (por ejemplo `/home/claude/work/...`); hay que ajustarlas al equipo donde se ejecuten.

## Entorno

- R 4.3.3 con `data.table`, `lme4` 1.1-35.1, `ggplot2`, `scales`, `ragg`, `officer` y `flextable`. Fuente Liberation Sans para las figuras.
- Python 3 con `pandas`, `numpy`, `pyarrow`, `matplotlib` y `openpyxl`; `bash`, `unar`, `iconv` y `awk` para la preparación de las bases.
- Los modelos multinivel con IC de perfil tardan entre 30 y 60 minutos.

## Licencias

Código: MIT (`LICENSE`). Contenido (suplemento, tablas, cifras, figuras): CC BY 4.0 (`LICENSE-CONTENIDO.md`).

## Cómo citar

[Completar con la referencia del artículo y el DOI de Zenodo cuando estén disponibles.]
