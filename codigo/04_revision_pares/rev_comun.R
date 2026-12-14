# =============================================================================
# Revisión por pares (Revista Chilena de Neuropsiquiatría) — código común
# Reperfusión del ACV isquémico en la red pública chilena (GRD FONASA 2019–2025)
#
# Este archivo NO cambia el diseño: copia sin modificaciones las definiciones de
# analisis_fase2.R y analisis_fase5.R (cohorte, factores, lista MINSAL 2020,
# nombres de hospitales, Wilson, formato chileno, OR mediana). Lo cargan los scripts rev_*.R.
# Uso: source("rev_comun.R") tras definir f_in (ruta de base_analitica_acv_2019_2025.csv).
# =============================================================================
suppressPackageStartupMessages({
  library(data.table); library(ggplot2); library(scales)
})
if (!isTRUE(l10n_info()[["UTF-8"]]))
  stop("Ejecute en un locale UTF-8, p. ej.: LANG=C.UTF-8 Rscript ...")

d <- fread(f_in, encoding = "UTF-8",
           colClasses = list(character = c("cod_hospital_indice", "cod_hospital_trombectomia",
                                           "grd_indice", "comuna_res")))
# Verificación frente a las fases 2 y 5 (idéntica a analisis_fase5.R)
verif <- data.table(
  control = c("Episodios", "Solo trombólisis", "Trombectomía", "Sin ingresos por traslado",
              "Sin subregistro (D9)", "Servicios de salud"),
  esperado = c(86091, 6816, 1524, 75244, 78518, 29),
  observado = c(nrow(d), sum(d$reperfusion == "solo_trombolisis"), sum(d$reperfusion == "trombectomia"),
                nrow(d[traslado_ingreso == 0]), nrow(d[subregistro_tl_hosp == 0]),
                uniqueN(d$servicio_salud_res)))
verif[, coincide := esperado == observado]
stopifnot(all(verif$coincide))

MACRO <- c("Norte", "Centro", "Metropolitana", "Sur", "Austral")
EDAD  <- c("<45", "45-54", "55-64", "65-74", "75-84", ">=85")
CHAR  <- c("0", "1", "2", ">=3")
REP   <- c("sin_reperfusion", "solo_trombolisis", "trombectomia")

# Lista MINSAL de septiembre de 2020 (fase 5): servicio de residencia con centro de trombectomía
SS_CENTRO <- c("METROPOLITANO SUR", "METROPOLITANO ORIENTE", "METROPOLITANO SURORIENTE",
               "METROPOLITANO CENTRAL", "VALPARAISO SAN ANTONIO", "CONCEPCIÓN",
               "ARAUCANÍA SUR", "DEL RELONCAVÍ")
stopifnot(all(SS_CENTRO %in% d$servicio_salud_res))

prep <- function(x, outcome) {   # fase 5 (= fase 2 + centro_te)
  x <- copy(x)
  x[, rep_cat  := factor(get(outcome), levels = REP)]
  x[, tl       := as.integer(rep_cat == "solo_trombolisis")]
  x[, te       := as.integer(rep_cat == "trombectomia")]
  x[, rep_any  := as.integer(rep_cat != "sin_reperfusion")]
  x[, macrozona := factor(macrozona, levels = MACRO)]
  x[, macro_ref := relevel(macrozona, ref = "Metropolitana")]
  x[, grupo_edad := factor(grupo_edad, levels = EDAD)]
  x[, sexo := factor(sexo, levels = c("hombre", "mujer"))]
  x[, charlson_cat := factor(as.character(charlson_cat), levels = CHAR)]
  x[, anio_f := factor(anio)]
  x[, ss := factor(servicio_salud_res)]
  x[, centro_te := as.integer(servicio_salud_res %in% SS_CENTRO)]
  x
}
x <- prep(d, "reperfusion")
stopifnot(sum(x$te) == 1524, sum(x$tl) == 6816, sum(x$centro_te == 1 & !duplicated(x$ss)) == 8)

# Utilidades (idénticas a las fases 2 y 5)
wilson <- function(xx, n, z = qnorm(0.975)) {
  p <- xx / n; den <- 1 + z^2 / n
  c <- (p + z^2 / (2 * n)) / den
  h <- z * sqrt(p * (1 - p) / n + z^2 / (4 * n^2)) / den
  list(p = p, lo = pmax(0, c - h), hi = pmin(1, c + h))
}
num <- function(v, k = 1) ifelse(is.na(v), "–",
  sub("^-", "−", formatC(round(v, k), format = "f", digits = k, big.mark = ".", decimal.mark = ",")))
ent <- function(v) formatC(v, format = "d", big.mark = ".", decimal.mark = ",")
fmt_ci <- function(p, l, u, k = 1) paste0(num(p, k), " (", num(l, k), "–", num(u, k), ")")
mor <- function(s2) exp(qnorm(0.75) * sqrt(2 * s2))

# Hospitales con trombectomía (fase 5, tabla A6): nombre DEIS y servicio de ubicación
HOSP <- data.table(
  cod = c("114101", "111195", "118100", "113100", "112104", "121109", "112100", "106100", "124105",
          "110120", "114103", "117101", "120101", "109100", "110100", "119100", "112101", "107100",
          "114105", "105100", "106103", "108100", "110150", "111101", "113180", "122100"),
  hospital = c("Complejo Hospitalario Dr. Sótero del Río", "Hospital de Urgencia Asistencia Pública",
    "Hospital Clínico Regional Dr. Guillermo Grant Benavente", "Hospital Barros Luco Trudeau",
    "Instituto de Neurocirugía Dr. Alfonso Asenjo", "Hospital Dr. Hernán Henríquez Aravena",
    "Hospital del Salvador", "Hospital Carlos Van Buren", "Hospital de Puerto Montt",
    "Hospital Félix Bulnes Cerda", "Hospital Padre Alberto Hurtado", "Hospital Clínico Herminda Martín",
    "Complejo Asistencial Dr. Víctor Ríos Ruiz", "Complejo Hospitalario San José",
    "Hospital San Juan de Dios (Santiago)", "Hospital Las Higueras", "Hospital Dr. Luis Tisné Brousse",
    "Hospital Dr. Gustavo Fricke", "Hospital Clínico Metropolitano La Florida",
    "Hospital San Juan de Dios (La Serena)", "Hospital Claudio Vicuña (San Antonio)",
    "Hospital San Camilo (San Felipe)", "Hospital San José (Melipilla)",
    "Hospital Clínico Metropolitano El Carmen", "Hospital El Pino", "Hospital Base Valdivia"),
  ss_ubicacion = c("METROPOLITANO SURORIENTE", "METROPOLITANO CENTRAL", "CONCEPCIÓN", "METROPOLITANO SUR",
    "METROPOLITANO ORIENTE", "ARAUCANÍA SUR", "METROPOLITANO ORIENTE", "VALPARAISO SAN ANTONIO",
    "DEL RELONCAVÍ", "METROPOLITANO OCCIDENTE", "METROPOLITANO SURORIENTE", "ÑUBLE", "BIOBIO",
    "METROPOLITANO NORTE", "METROPOLITANO OCCIDENTE", "TALCAHUANO", "METROPOLITANO ORIENTE",
    "VIÑA DEL MAR QUILLOTA", "METROPOLITANO SURORIENTE", "COQUIMBO", "VALPARAISO SAN ANTONIO",
    "ACONCAGUA", "METROPOLITANO OCCIDENTE", "METROPOLITANO CENTRAL", "METROPOLITANO SUR", "VALDIVIA"),
  lista_minsal_2020 = c(1, 1, 1, 1, 1, 1, 0, 1, 1, rep(0, 17)))
stopifnot(setequal(HOSP$cod, unique(x[te == 1, cod_hospital_trombectomia])), sum(HOSP$lista_minsal_2020) == 8)
# Nombre corto para tablas y texto
HOSP[, hospital_corto := c("Sótero del Río", "Posta Central (HUAP)", "Grant Benavente", "Barros Luco",
  "Instituto Asenjo", "Hernán Henríquez Aravena", "Del Salvador", "Van Buren", "Puerto Montt",
  "Félix Bulnes", "Padre Hurtado", "Herminda Martín", "Víctor Ríos Ruiz", "San José (Santiago)",
  "San Juan de Dios (Santiago)", "Las Higueras", "Luis Tisné", "Gustavo Fricke", "La Florida",
  "San Juan de Dios (La Serena)", "Claudio Vicuña", "San Camilo", "San José (Melipilla)",
  "El Carmen", "El Pino", "Base Valdivia")]

nombre_ss <- c("ACONCAGUA" = "Aconcagua", "ANTOFAGASTA" = "Antofagasta", "ARAUCANÍA NORTE" = "Araucanía Norte",
  "ARAUCANÍA SUR" = "Araucanía Sur", "ARAUCO" = "Arauco", "ARICA" = "Arica", "ATACAMA" = "Atacama",
  "AYSEN" = "Aysén", "BIOBIO" = "Biobío", "CHILOÉ" = "Chiloé", "CONCEPCIÓN" = "Concepción",
  "COQUIMBO" = "Coquimbo", "DEL MAULE" = "Maule", "DEL RELONCAVÍ" = "Reloncaví", "IQUIQUE" = "Iquique",
  "LIBERTADOR B. O HIGGINS" = "O'Higgins", "MAGALLANES" = "Magallanes",
  "METROPOLITANO CENTRAL" = "Metropolitano Central", "METROPOLITANO NORTE" = "Metropolitano Norte",
  "METROPOLITANO OCCIDENTE" = "Metropolitano Occidente", "METROPOLITANO ORIENTE" = "Metropolitano Oriente",
  "METROPOLITANO SUR" = "Metropolitano Sur", "METROPOLITANO SURORIENTE" = "Metropolitano Sur Oriente",
  "OSORNO" = "Osorno", "TALCAHUANO" = "Talcahuano", "VALDIVIA" = "Valdivia",
  "VALPARAISO SAN ANTONIO" = "Valparaíso San Antonio", "VIÑA DEL MAR QUILLOTA" = "Viña del Mar Quillota",
  "ÑUBLE" = "Ñuble")
stopifnot(all(unique(x$servicio_salud_res) %in% names(nombre_ss)))

# Servicios atípicos pedidos por la revisión (Figura 2 y Tabla 3)
SS_ATIPICOS <- c("ARAUCO", "METROPOLITANO NORTE", "METROPOLITANO OCCIDENTE",
                 "VALPARAISO SAN ANTONIO", "DEL RELONCAVÍ")
