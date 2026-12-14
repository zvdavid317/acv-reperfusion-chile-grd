# Diccionario de la base analítica por episodio

La base (`base_analitica_acv_2019_2025.csv`, 86.091 episodios, 45 columnas, UTF-8, separador coma) se genera con `codigo/01_construccion_base/` a partir de las bases GRD públicas de FONASA 2019–2025. Una fila es un episodio de ACV isquémico (diagnóstico principal I63, sin I63.6, edad de 18 años o más).

| Variable | Descripción |
|---|---|
| id_episodio | Identificador correlativo (sin dato personal) |
| anio | Año de la base GRD (año de egreso) |
| cod_hospital_indice | Código DEIS del hospital del egreso índice |
| cod_hospital_trombectomia | Hospital donde se registró el 39.74 (vacío si no hubo trombectomía) |
| sexo | hombre / mujer |
| edad | Edad exacta en años al ingreso (vacía en 2025) |
| grupo_edad | <45, 45-54, 55-64, 65-74, 75-84, >=85 (todos los años) |
| servicio_salud_res | Servicio de salud de residencia (variable SERVICIO_SALUD de FONASA) |
| region_res | Región derivada del servicio de salud |
| macrozona | Norte, Centro, Metropolitana, Sur, Austral |
| comuna_res | Comuna de residencia (vacía en 2025) |
| diag_principal | Código CIE-10 I63.x |
| tipo_ingreso / tipo_procedencia | Variables originales del egreso índice |
| traslado_ingreso | 1 = el egreso índice llegó desde otro hospital |
| n_egresos_episodio | Egresos fusionados en el episodio (1 a 4) |
| trombolisis | 1 = 99.10 en cualquier egreso del episodio |
| trombectomia | 1 = 39.74 en cualquier egreso del episodio |
| reperfusion | Desenlace principal: sin_reperfusion / solo_trombolisis / trombectomia (con o sin trombólisis) |
| reperfusion_indice | Igual, pero solo con el egreso índice (para el análisis de sensibilidad sin ingresos por traslado) |
| charlson / charlson_cat | Índice de Charlson (Quan 2005, pesos originales) sin enfermedad cerebrovascular ni hemiplejia; categorías 0, 1, 2, >=3 |
| ch_* | Dominios de Charlson (0/1) |
| fallecido | 1 = muerte en cualquier egreso del episodio |
| tipo_alta_indice | Tipo de alta del egreso índice |
| estada_indice / estada_episodio | Días de estada (episodio = del ingreso índice al último alta) |
| grd_indice / corte_outlier_grd / outlier_sup | GRD del egreso índice, corte P75 + 1,5·RIC del GRD en el año, 1 = outlier superior |
| subregistro_tl_hosp | 1 = hospital-año con >=100 episodios y trombólisis <2% (probable subregistro de 99.10) |

## Notas

- Un episodio puede reunir hasta 4 egresos: el egreso índice y los egresos de hospitales receptores de traslado (ventana de ±1 día, hasta 3 traslados encadenados).
- El 99.10 (inyección de agente trombolítico) y el 39.74 (retirada endovascular de obstrucción de vaso de cabeza y cuello) se buscan en los 30 campos de procedimiento. El CIE-9 no distingue entre alteplase y tenecteplase.
- En 2025 las bases no traen fecha de nacimiento ni comuna; por eso `edad` y `comuna_res` quedan vacías ese año y `grupo_edad` se obtiene del tramo de edad.
- El nivel de severidad IR-GRD y el peso relativo no se incluyen en la base, para que no se usen como covariables.
