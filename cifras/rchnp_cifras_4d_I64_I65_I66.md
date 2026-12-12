# RChNP, punto 4d — Egresos I64, I65 e I66 con códigos de reperfusión (solo descriptivo)

Fecha: 2026-12-09. No modifica la cohorte, las decisiones D1–D9 ni la base analítica.

**Fuente y criterios.** Bases GRD públicas de FONASA 2019–2025 con todos los egresos (archivos originales convertidos a UTF-8). Diagnóstico principal I64, I65.x o I66.x; como referencia, I63.x sin I63.6. Unidad: egreso (los traslados no se fusionan). Adultos: 18 años o más exactos en 2019–2024 y tramo de 20 o más en 2025. Se buscaron 99.10 y 39.74 en PROCEDIMIENTO1–30, solo entre adultos.

**Script.** `rev_4d_I64_I65_I66.py`, escrito por Claude según los criterios del autor, porque el script original no llegó al chat. Ajustes de lectura, que no cambian los criterios: codificación por año, fechas en formato año-mes-día o día-mes-año (2023 en adelante), fechas "DESCONOCIDO" contadas como sin edad, y omisión de una línea mal formada en 2022 (J69.0).

## Control
I63 sin I63.6, todas las edades, 2019–2025: **86.897**. Es igual al diagrama de flujo antes del filtro de edad (86.897). En adultos: **86.765**, igual al diagrama de flujo después del filtro de edad (86.765).

## Cifras 2019–2025 (adultos)

| Diagnóstico principal | Egresos adultos | Con 99.10 | Con 39.74 | Con 99.10 o 39.74 | % |
|---|---|---|---|---|---|
| I63 sin I63.6 (referencia) | 86.765 | 7.373 | 1.552 | 8.398 | 9,68 |
| I64 | 2.334 | 110 | 11 | 119 | 5,10 |
| I65 | 1.991 | 50 | 20 | 65 | 3,26 |
| I66 | 3.142 | 401 | 111 | 480 | 15,28 |
| I64 + I65 + I66 | 7.467 | 561 | 142 | 664 | 8,89 |

- Los egresos I64 + I65 + I66 equivalen al 8,6% de los egresos I63 de referencia.
- Del total de egresos con 99.10 o 39.74 en diagnósticos I63–I66, el 7,3% (664 de 9.062) tiene diagnóstico principal fuera de I63. Por código: 99.10, 7,1% (561 de 7.934); 39.74, 8,4% (142 de 1.694).
- I66 concentra la mayor parte (480 de 664) y tiene una proporción de reperfusión mayor que la de I63 (15,3% contra 9,7%).

## Por año (adultos): egresos / con 99.10 o 39.74

| Año | I63 ref. | I64 | I65 | I66 | I64 + I65 + I66 |
|---|---|---|---|---|---|
| 2019 | 12.000 / 933 | 424 / 17 | 288 / 6 | 349 / 41 | 1.061 / 64 |
| 2020 | 9.923 / 916 | 417 / 21 | 179 / 2 | 386 / 47 | 982 / 70 |
| 2021 | 10.745 / 1.005 | 267 / 10 | 217 / 7 | 427 / 73 | 911 / 90 |
| 2022 | 11.665 / 1.066 | 330 / 18 | 276 / 12 | 481 / 74 | 1.087 / 104 |
| 2023 | 12.605 / 1.281 | 354 / 22 | 307 / 12 | 562 / 96 | 1.223 / 130 |
| 2024 | 14.379 / 1.478 | 342 / 13 | 342 / 14 | 450 / 78 | 1.134 / 105 |
| 2025 | 15.448 / 1.719 | 200 / 18 | 382 / 12 | 487 / 71 | 1.069 / 101 |

Detalle completo (todas las edades, sin edad válida, 99.10 y 39.74 por separado) en `cifras_4d_I64_I65_I66.csv` y `.txt`.

Nota: las cifras I63 de esta tabla son por egreso. No coinciden con la base analítica (86.091 episodios), porque ahí los traslados se fusionan (D1) y se excluyen los casos con servicio de salud o sexo desconocido.
