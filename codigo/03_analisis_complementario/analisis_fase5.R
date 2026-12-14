# =============================================================================
# Reperfusión del ACV isquémico en la red pública chilena (GRD FONASA 2019–2025)
# Fase 5 — Análisis complementarios A1–A8
#
# Uso:  LANG=C.UTF-8 Rscript analisis_fase5.R <base_analitica.csv> <dir_deis> <dir_salida> [--reusar]
#       <dir_deis>: carpeta con subcarpetas 2019 ... 2025, cada una con el CSV de egresos DEIS.
#       --reusar: usa los modelos guardados en <dir_salida>/resultados/modelos_fase5.rds
#                 (los modelos multinivel con IC de perfil tardan ~30–60 min).
# Requiere: R >= 4.3, data.table, lme4, ggplot2, scales, officer, flextable
# Probado con R 4.3.3, lme4 1.1-35.1 (las mismas versiones de la fase 2).
#
# Análisis:
#   A1. Logística multinivel de trombectomía; A1a sin covariable de servicio; A1b + centro_te;
#       A1c = A1a/A1b con el análisis sin ingresos por traslado.
#   A2. Trombólisis total (cualquier 99.10) por año y macrozona; VPA; % de trombectomías con 99.10.
#   A3. Brecha absoluta frente a la proporción metropolitana (escenario, sin IC).
#   A4. Cohorte cerrada de hospitales (presentes en GRD desde 2019): VPA de trombólisis total y trombectomía.
#   A5. Macrorregiones MINSAL 2020: trombectomía por macrorregión y año; centros por macrorregión;
#       modelo de cualquier reperfusión con macrorregión en lugar de macrozona (sensibilidad R8).
#   A6. Trombectomías por hospital de realización y año.
#   A7. Cobertura GRD frente a egresos DEIS (ver sección A7: la especificación original no es
#       interpretable con las bases DEIS; se ejecuta igual y se agrega la alternativa mínima).
#   A8. Figura 2 con marca de los servicios con centro_te = 1.
# =============================================================================

suppressPackageStartupMessages({
  library(data.table); library(lme4); library(ggplot2); library(scales)
  library(officer); library(flextable)
})
if (!isTRUE(l10n_info()[["UTF-8"]]))
  stop("Ejecute el script en un locale UTF-8, p. ej.: LANG=C.UTF-8 Rscript analisis_fase5.R ...")
args <- commandArgs(trailingOnly = TRUE)
if (length(args) < 3) stop("Uso: Rscript analisis_fase5.R <base.csv> <dir_deis> <dir_salida> [--reusar]")
f_in <- args[1]; dir_deis <- args[2]; out <- args[3]
for (s in c("tablas", "figuras", "resultados"))
  dir.create(file.path(out, s), recursive = TRUE, showWarnings = FALSE)
set.seed(20261026)
RES <- function(f) file.path(out, "resultados", f)

# ----------------------------------------------------------------------------
# 0. Datos, verificación frente a la fase 2 y factores
# ----------------------------------------------------------------------------
d <- fread(f_in, encoding = "UTF-8",
           colClasses = list(character = c("cod_hospital_indice", "cod_hospital_trombectomia",
                                           "grd_indice", "comuna_res")))
verif <- data.table(
  control = c("Episodios", "Solo trombólisis", "Trombectomía", "Sin ingresos por traslado",
              "Sin subregistro (D9)", "Servicios de salud"),
  esperado = c(86091, 6816, 1524, 75244, 78518, 29),
  observado = c(nrow(d), sum(d$reperfusion == "solo_trombolisis"), sum(d$reperfusion == "trombectomia"),
                nrow(d[traslado_ingreso == 0]), nrow(d[subregistro_tl_hosp == 0]),
                uniqueN(d$servicio_salud_res)))
verif[, coincide := esperado == observado]
print(verif); fwrite(verif, RES("verificacion_base_fase2.csv"))
stopifnot(all(verif$coincide))

MACRO <- c("Norte", "Centro", "Metropolitana", "Sur", "Austral")
EDAD  <- c("<45", "45-54", "55-64", "65-74", "75-84", ">=85")
CHAR  <- c("0", "1", "2", ">=3")
REP   <- c("sin_reperfusion", "solo_trombolisis", "trombectomia")

# centro_te: servicio de residencia con hospital público con trombectomía en septiembre de 2020
# (lista oficial MINSAL, ref. 14). Fuente externa a los datos.
SS_CENTRO <- c("METROPOLITANO SUR",        # Hospital Barros Luco Trudeau
               "METROPOLITANO ORIENTE",    # Instituto de Neurocirugía Asenjo
               "METROPOLITANO SURORIENTE", # Complejo Hospitalario Sótero del Río
               "METROPOLITANO CENTRAL",    # Hospital de Urgencia Asistencia Pública
               "VALPARAISO SAN ANTONIO",   # Hospital Carlos Van Buren
               "CONCEPCIÓN",               # Hospital Guillermo Grant Benavente
               "ARAUCANÍA SUR",            # Hospital Hernán Henríquez Aravena
               "DEL RELONCAVÍ")            # Hospital de Puerto Montt
stopifnot(all(SS_CENTRO %in% d$servicio_salud_res))

# Macrorregiones MINSAL 2020 (A5)
MACROREG <- c("Norte", "Centro Norte", "Centro", "Centro Sur", "Sur", "Extremo Sur")
SS_MACROREG <- c(
  "ARICA" = "Norte", "IQUIQUE" = "Norte", "ANTOFAGASTA" = "Norte", "ATACAMA" = "Norte",
  "COQUIMBO" = "Centro Norte", "VIÑA DEL MAR QUILLOTA" = "Centro Norte",
  "VALPARAISO SAN ANTONIO" = "Centro Norte", "ACONCAGUA" = "Centro Norte",
  "METROPOLITANO CENTRAL" = "Centro", "METROPOLITANO NORTE" = "Centro", "METROPOLITANO OCCIDENTE" = "Centro",
  "METROPOLITANO ORIENTE" = "Centro", "METROPOLITANO SUR" = "Centro", "METROPOLITANO SURORIENTE" = "Centro",
  "LIBERTADOR B. O HIGGINS" = "Centro Sur", "DEL MAULE" = "Centro Sur",
  "ÑUBLE" = "Sur", "CONCEPCIÓN" = "Sur", "TALCAHUANO" = "Sur", "BIOBIO" = "Sur", "ARAUCO" = "Sur",
  "ARAUCANÍA NORTE" = "Sur",
  "ARAUCANÍA SUR" = "Extremo Sur", "VALDIVIA" = "Extremo Sur", "OSORNO" = "Extremo Sur",
  "DEL RELONCAVÍ" = "Extremo Sur", "CHILOÉ" = "Extremo Sur", "AYSEN" = "Extremo Sur", "MAGALLANES" = "Extremo Sur")
stopifnot(length(SS_MACROREG) == 29, setequal(names(SS_MACROREG), unique(d$servicio_salud_res)))

prep <- function(x, outcome) {
  x <- copy(x)
  x[, rep_cat  := factor(get(outcome), levels = REP)]
  x[, tl       := as.integer(rep_cat == "solo_trombolisis")]
  x[, te       := as.integer(rep_cat == "trombectomia")]
  x[, rep_any  := as.integer(rep_cat != "sin_reperfusion")]
  x[, macrozona := factor(macrozona, levels = MACRO)]
  x[, macro_ref := relevel(macrozona, ref = "Metropolitana")]
  x[, macroreg := factor(SS_MACROREG[servicio_salud_res], levels = MACROREG)]
  x[, macroreg_ref := relevel(macroreg, ref = "Centro")]
  x[, grupo_edad := factor(grupo_edad, levels = EDAD)]
  x[, sexo := factor(sexo, levels = c("hombre", "mujer"))]
  x[, charlson_cat := factor(as.character(charlson_cat), levels = CHAR)]
  x[, anio_f := factor(anio)]
  x[, ss := factor(servicio_salud_res)]
  x[, centro_te := as.integer(servicio_salud_res %in% SS_CENTRO)]
  x
}
x  <- prep(d, "reperfusion")                                   # análisis principal
xo <- prep(d[traslado_ingreso == 0], "reperfusion_indice")     # sin ingresos por traslado
# Trombólisis total: 99.10 en cualquier egreso del episodio (principal) o en el egreso índice
# (el análisis sin ingresos por traslado no se usa en A2).
x[, tl_total := as.integer(trombolisis == 1)]
stopifnot(sum(x$te) == 1524, sum(x$tl) == 6816)

# ----------------------------------------------------------------------------
# Utilidades (idénticas a la fase 2)
# ----------------------------------------------------------------------------
wilson <- function(xx, n, z = qnorm(0.975)) {
  p <- xx / n; den <- 1 + z^2 / n
  c <- (p + z^2 / (2 * n)) / den
  h <- z * sqrt(p * (1 - p) / n + z^2 / (4 * n^2)) / den
  list(p = p, lo = pmax(0, c - h), hi = pmin(1, c + h))
}
num <- function(v, k = 1) ifelse(is.na(v), "–",
  sub("^-", "−", formatC(round(v, k), format = "f", digits = k, big.mark = ".", decimal.mark = ",")))
ent <- function(v) formatC(v, format = "d", big.mark = ".", decimal.mark = ",")
pval <- function(p) ifelse(is.na(p), "–", ifelse(p < 0.001, "<0,001", num(p, 3)))
fmt_ci <- function(p, l, u, k = 1) paste0(num(p, k), " (", num(l, k), "–", num(u, k), ")")
mor <- function(s2) exp(qnorm(0.75) * sqrt(2 * s2))

vpa_fit <- function(agg, min_eventos = 10) {
  ev <- sum(agg$eventos)
  if (ev < min_eventos)
    return(data.table(eventos = ev, vpa = NA_real_, li = NA_real_, ls = NA_real_,
                      p = NA_real_, dispersion = NA_real_, modelo = "no estimable (<10 eventos)"))
  agg <- copy(agg)[, t := anio - 2019]
  m <- glm(eventos ~ t + offset(log(n)), family = poisson, data = agg)
  phi <- sum(residuals(m, type = "pearson")^2) / df.residual(m)
  if (phi > 1) {
    m <- glm(eventos ~ t + offset(log(n)), family = quasipoisson, data = agg)
    q <- qt(0.975, df.residual(m)); fam <- "cuasi-Poisson"
  } else { q <- qnorm(0.975); fam <- "Poisson" }
  sm <- summary(m)$coefficients
  b <- sm["t", 1]; se <- sm["t", 2]; p <- sm["t", 4]
  data.table(eventos = ev, vpa = 100 * (exp(b) - 1), li = 100 * (exp(b - q * se) - 1),
             ls = 100 * (exp(b + q * se) - 1), p = p, dispersion = phi, modelo = fam)
}

# Proporciones anuales por macrozona y nacional para un indicador 0/1
prop_anual <- function(xx, var, etiqueta) {
  a <- xx[, .(eventos = sum(get(var)), n = .N), by = .(macrozona = as.character(macrozona), anio)]
  b <- xx[, .(eventos = sum(get(var)), n = .N), by = .(anio)][, macrozona := "Nacional"]
  ab <- rbind(a, b, use.names = TRUE)
  w <- wilson(ab$eventos, ab$n)
  ab[, `:=`(desenlace = etiqueta, pct = 100 * w$p, li = 100 * w$lo, ls = 100 * w$hi)]
  ab[, macrozona := factor(macrozona, levels = c("Nacional", MACRO))]
  setorder(ab, macrozona, anio); ab[]
}
# VPA por macrozona + heterogeneidad (interacción año × macrozona), como en la fase 2
tendencia <- function(pr) {
  r <- rbindlist(lapply(levels(pr$macrozona), function(mz)
    cbind(data.table(desenlace = pr$desenlace[1], macrozona = mz), vpa_fit(pr[macrozona == mz]))))
  ok <- r[macrozona != "Nacional" & !is.na(vpa), macrozona]
  agg <- pr[macrozona %in% ok][, t := anio - 2019][, macrozona := droplevels(macrozona)]
  p_het <- NA_real_
  if (length(ok) > 1) {
    m1 <- glm(eventos ~ macrozona + t + offset(log(n)), family = poisson, data = agg)
    m2 <- glm(eventos ~ macrozona * t + offset(log(n)), family = poisson, data = agg)
    phi <- sum(residuals(m2, type = "pearson")^2) / df.residual(m2)
    if (phi > 1) {
      m1 <- update(m1, family = quasipoisson); m2 <- update(m2, family = quasipoisson)
      p_het <- anova(m1, m2, test = "F")$`Pr(>F)`[2]
    } else p_het <- anova(m1, m2, test = "LRT")$`Pr(>Chi)`[2]
  }
  r[, `:=`(p_heterogeneidad = p_het, macrozonas_het = paste(ok, collapse = ", "))]
  r[]
}

# ----------------------------------------------------------------------------
# Modelos multinivel (cuadratura de Gauss-Hermite adaptativa sobre patrones agregados)
# ----------------------------------------------------------------------------
CTRL <- glmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 2e5))
ajustar <- function(f, ag) {
  m <- tryCatch(glmer(f, data = ag, family = binomial, nAGQ = 10, control = CTRL),
                error = function(e) NULL)
  metodo <- "AGHQ 10 puntos"
  if (is.null(m) || length(m@optinfo$conv$lme4$messages)) {
    cat("  AGHQ no convergió; se usa aproximación de Laplace\n")
    m <- glmer(f, data = ag, family = binomial, nAGQ = 1, control = CTRL); metodo <- "Laplace"
  }
  attr(m, "metodo") <- metodo; m
}
sigma_ic <- function(m) {
  ci <- tryCatch(confint(m, parm = "theta_", method = "profile", oldNames = FALSE),
                 error = function(e) matrix(NA_real_, 1, 2))
  as.numeric(ci[1, ])^2
}
tabla_or <- function(m) {
  b <- fixef(m); se <- sqrt(diag(as.matrix(vcov(m))))
  data.table(termino = names(b), or = exp(b), li = exp(b - 1.96 * se), ls = exp(b + 1.96 * se),
             p = 2 * pnorm(-abs(b / se)))[termino != "(Intercept)"]
}
resumen_re <- function(m, nombre) {
  s2 <- VarCorr(m)$ss[1]; ci <- sigma_ic(m)
  data.table(modelo = nombre, sigma2 = s2, sigma2_li = ci[1], sigma2_ls = ci[2],
             mor = mor(s2), mor_li = mor(ci[1]), mor_ls = mor(ci[2]),
             icc = s2 / (s2 + pi^2 / 3), metodo = attr(m, "metodo"),
             conv = paste(m@optinfo$conv$lme4$messages, collapse = "; "))
}
blup_ss <- function(m, nombre) {
  re <- ranef(m, condVar = TRUE)$ss
  sd <- sqrt(as.numeric(attr(re, "postVar")))
  data.table(servicio_salud_res = rownames(re), modelo = nombre, u = re[, 1], u_sd = sd,
             or_ss = exp(re[, 1]), or_li = exp(re[, 1] - 1.96 * sd), or_ls = exp(re[, 1] + 1.96 * sd))
}

# A1: trombectomía
modelo_te <- function(xx, etiqueta) {
  cat("\n== A1", etiqueta, ":", nrow(xx), "episodios,", sum(xx$te), "trombectomías\n")
  ag <- xx[, .(ev = sum(te), n = .N), by = .(ss, centro_te, grupo_edad, sexo, anio_f, charlson_cat)]
  ag[, no_ev := n - ev]
  fa <- cbind(ev, no_ev) ~ grupo_edad + sexo + anio_f + charlson_cat + (1 | ss)
  fb <- cbind(ev, no_ev) ~ centro_te + grupo_edad + sexo + anio_f + charlson_cat + (1 | ss)
  ma <- ajustar(fa, ag); mb <- ajustar(fb, ag)
  # OR, efectos por servicio y prueba RV ANTES del perfil: confint(profile) modifica el estado
  # interno (entorno pp) del objeto merMod, y vcov() y ranef() leen ese estado.
  or <- rbind(cbind(modelo = "A1a", tabla_or(ma)), cbind(modelo = "A1b", tabla_or(mb)))
  bl <- rbind(blup_ss(ma, "A1a"), blup_ss(mb, "A1b"))
  p_lrt <- anova(ma, mb)$`Pr(>Chisq)`[2]
  re <- rbind(resumen_re(ma, "A1a sin centro_te"), resumen_re(mb, "A1b con centro_te"))
  re[, pcv := c(NA, 1 - sigma2[2] / sigma2[1])]
  list(etiqueta = etiqueta, or = or, re = re, p_lrt_centro = p_lrt, blup = bl,
       n = nrow(xx), eventos = sum(xx$te), n_ss = nlevels(droplevels(xx$ss)))
}

# A5: cualquier reperfusión con macrorregión (sensibilidad R8)
modelo_macroreg <- function(xx) {
  cat("\n== A5 modelo de cualquier reperfusión con macrorregión\n")
  ag <- xx[, .(ev = sum(rep_any), n = .N), by = .(ss, macroreg_ref, grupo_edad, sexo, anio_f, charlson_cat)]
  ag[, no_ev := n - ev]
  fi <- cbind(ev, no_ev) ~ grupo_edad + sexo + anio_f + charlson_cat + (1 | ss)
  ff <- cbind(ev, no_ev) ~ macroreg_ref + grupo_edad + sexo + anio_f + charlson_cat + (1 | ss)
  mi <- ajustar(fi, ag); mf <- ajustar(ff, ag)
  or <- tabla_or(mf); p_global <- anova(mi, mf)$`Pr(>Chisq)`[2]   # antes del perfil
  re <- rbind(resumen_re(mi, "sin macrorregión"), resumen_re(mf, "con macrorregión"))
  re[, pcv := c(NA, 1 - sigma2[2] / sigma2[1])]
  list(or = or, re = re, p_global = p_global, n = nrow(xx), eventos = sum(xx$rep_any))
}

f_rds <- RES("modelos_fase5.rds")
REUSAR <- "--reusar" %in% args && file.exists(f_rds)
M <- if (REUSAR) readRDS(f_rds) else list()
if (is.null(M$A1))  { M$A1  <- modelo_te(x,  "principal");          saveRDS(M, f_rds) }
if (is.null(M$A1c)) { M$A1c <- modelo_te(xo, "sin ingresos por traslado"); saveRDS(M, f_rds) }
if (is.null(M$A5))  { M$A5  <- modelo_macroreg(x);                  saveRDS(M, f_rds) }

for (k in c("A1", "A1c")) {
  fwrite(M[[k]]$or, RES(paste0(k, "_or.csv")))
  fwrite(M[[k]]$re, RES(paste0(k, "_efecto_aleatorio.csv")))
  fwrite(M[[k]]$blup, RES(paste0(k, "_efectos_por_servicio.csv")))
}
fwrite(M$A5$or, RES("A5_or_macrorregion.csv")); fwrite(M$A5$re, RES("A5_efecto_aleatorio.csv"))

# Servicios: trombectomía cruda, centro_te y efecto por servicio (A1a/A1b), para describir atípicos
ss_tab <- x[, .(macrozona = as.character(macrozona[1]), macrorregion = as.character(macroreg[1]),
                centro_te = centro_te[1], episodios = .N, trombectomias = sum(te)), by = servicio_salud_res]
w <- wilson(ss_tab$trombectomias, ss_tab$episodios)
ss_tab[, `:=`(pct = 100 * w$p, li = 100 * w$lo, ls = 100 * w$hi)]
bl <- dcast(M$A1$blup, servicio_salud_res ~ modelo, value.var = c("or_ss", "or_li", "or_ls"))
ss_tab <- merge(ss_tab, bl, by = "servicio_salud_res")
setorder(ss_tab, -pct)
fwrite(ss_tab, RES("A1_servicios_trombectomia.csv"))

# ----------------------------------------------------------------------------
# A2. Trombólisis total
# ----------------------------------------------------------------------------
cat("\n== A2\n")
pr_tlt <- prop_anual(x, "tl_total", "Trombólisis total")
vpa_tlt <- tendencia(pr_tlt)
pr_te <- prop_anual(x, "te", "Trombectomía")       # referencia para A4 (idéntica a la fase 2)
vpa_te <- tendencia(pr_te)
te_con_tl <- x[te == 1, .(con_tl = sum(trombolisis), n = .N), by = anio]
te_con_tl <- rbind(te_con_tl, x[te == 1, .(anio = "2019–2025", con_tl = sum(trombolisis), n = .N)])
w <- wilson(te_con_tl$con_tl, te_con_tl$n)
te_con_tl[, `:=`(pct = 100 * w$p, li = 100 * w$lo, ls = 100 * w$hi)]
fwrite(pr_tlt, RES("A2_trombolisis_total_proporciones.csv"))
fwrite(vpa_tlt, RES("A2_trombolisis_total_vpa.csv"))
fwrite(te_con_tl, RES("A2_trombectomias_con_trombolisis.csv"))
fwrite(vpa_te, RES("A2_trombectomia_vpa_referencia.csv"))

# ----------------------------------------------------------------------------
# A3. Brecha absoluta frente a la proporción metropolitana (escenario)
# ----------------------------------------------------------------------------
cat("\n== A3\n")
a3 <- x[, .(n = .N, te = sum(te)), by = .(anio, metro = macrozona == "Metropolitana", macrozona)]
pm <- a3[metro == TRUE, .(anio, p_metro = te / n)]
a3 <- merge(a3[metro == FALSE], pm, by = "anio")
a3[, esperadas := p_metro * n]
a3_mz <- dcast(a3, anio ~ macrozona, value.var = c("te", "esperadas"))
a3_tot <- a3[, .(episodios_fuera = sum(n), observadas = sum(te), esperadas = sum(esperadas)), by = .(anio, p_metro)]
a3_tot <- rbind(a3_tot, a3_tot[, .(anio = NA, p_metro = NA, episodios_fuera = sum(episodios_fuera),
                                   observadas = sum(observadas), esperadas = sum(esperadas))])
a3_tot[, `:=`(brecha = esperadas - observadas, brecha_pct_esperadas = 100 * (esperadas - observadas) / esperadas)]
a3_mzt <- a3[, .(episodios = sum(n), observadas = sum(te), esperadas = sum(esperadas)), by = macrozona]
a3_mzt[, brecha := esperadas - observadas]
fwrite(a3_tot, RES("A3_brecha_anual.csv")); fwrite(a3_mzt, RES("A3_brecha_por_macrozona.csv"))
print(a3_tot)

# ----------------------------------------------------------------------------
# A4. Cohorte cerrada de hospitales
# ----------------------------------------------------------------------------
# La base analítica no trae la tabla maestra de hospitales GRD por año. Según la fase 1,
# la base tuvo 65 hospitales en 2019–2022 y luego solo sumó hospitales (68, 72, 76).
# Operacionalización: hospitales con algún egreso índice de ACV antes de 2023 (ya estaban en GRD
# desde 2019); quedan fuera los que entran desde 2023.
cat("\n== A4\n")
h_primer <- x[, .(primer = min(anio)), by = cod_hospital_indice]
H_CERRADA <- h_primer[primer <= 2022, cod_hospital_indice]
x4 <- x[cod_hospital_indice %in% H_CERRADA]
a4_info <- data.table(hospitales_cohorte = length(H_CERRADA), hospitales_total = nrow(h_primer),
                      episodios = nrow(x4), pct_episodios = 100 * nrow(x4) / nrow(x),
                      hospitales_excluidos = paste(h_primer[primer > 2022, cod_hospital_indice], collapse = " "))
print(a4_info)
pr4_tlt <- prop_anual(x4, "tl_total", "Trombólisis total")
pr4_te  <- prop_anual(x4, "te", "Trombectomía")
a4 <- rbind(
  merge(tendencia(pr4_tlt)[, .(desenlace, macrozona, eventos_c = eventos, vpa_c = vpa, li_c = li, ls_c = ls)],
        vpa_tlt[, .(desenlace, macrozona, eventos, vpa, li, ls)], by = c("desenlace", "macrozona")),
  merge(tendencia(pr4_te)[, .(desenlace, macrozona, eventos_c = eventos, vpa_c = vpa, li_c = li, ls_c = ls)],
        vpa_te[, .(desenlace, macrozona, eventos, vpa, li, ls)], by = c("desenlace", "macrozona")))
a4[, dentro_ic_principal := ifelse(is.na(vpa_c) | is.na(li), NA, vpa_c >= li & vpa_c <= ls)]
a4[, macrozona := factor(macrozona, levels = c("Nacional", MACRO))]; setorder(a4, desenlace, macrozona)
a4_prop <- rbind(pr4_tlt, pr4_te)
fwrite(a4, RES("A4_cohorte_cerrada_vpa.csv")); fwrite(a4_info, RES("A4_cohorte_cerrada_info.csv"))
fwrite(a4_prop, RES("A4_cohorte_cerrada_proporciones.csv"))
print(a4)

# ----------------------------------------------------------------------------
# A6. Trombectomías por hospital de realización (antes de A5: A5 usa la ubicación de los hospitales)
# ----------------------------------------------------------------------------
# Nombres: sistema de códigos DEIS de MINSAL (interoperabilidad.minsal.cl, CodeSystem
# eis-establecimientoscodigodeis), consultado el 2026-10-26.
# Servicio de ubicación: servicio de residencia más frecuente de los egresos índice del hospital
# (≥87% en todos, salvo el Instituto Asenjo, centro nacional, ubicado en el Metropolitano Oriente).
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
# Control de la ubicación con los datos (servicio de residencia modal de los egresos índice)
modal <- x[, .N, by = .(cod_hospital_indice, servicio_salud_res)][order(-N)][
  , .(ss_modal = servicio_salud_res[1], pct_modal = 100 * N[1] / sum(N)), by = cod_hospital_indice]
HOSP <- merge(HOSP, modal, by.x = "cod", by.y = "cod_hospital_indice", all.x = TRUE)
HOSP[, macrorregion_ubicacion := SS_MACROREG[ss_ubicacion]]
a6 <- x[te == 1, .N, by = .(cod = cod_hospital_trombectomia, anio)]
a6w <- dcast(a6, cod ~ anio, value.var = "N", fill = 0)
a6w[, total := rowSums(.SD), .SDcols = as.character(2019:2025)]
a6w <- merge(HOSP, a6w, by = "cod"); setorder(a6w, -total)
a6w[, pct_nacional := 100 * total / sum(total)]
fwrite(a6w, RES("A6_trombectomias_por_hospital.csv"))
print(a6w[, .(cod, hospital, ss_ubicacion, ss_modal, total)])

# ----------------------------------------------------------------------------
# A5. Macrorregiones MINSAL 2020: descripción
# ----------------------------------------------------------------------------
cat("\n== A5 descriptivo\n")
a5 <- x[, .(trombectomias = sum(te), episodios = .N), by = .(macrorregion = as.character(macroreg), anio)]
a5 <- rbind(a5, x[, .(trombectomias = sum(te), episodios = .N, anio = "2019–2025"),
                  by = .(macrorregion = as.character(macroreg))], use.names = TRUE)
w <- wilson(a5$trombectomias, a5$episodios); a5[, `:=`(pct = 100 * w$p, li = 100 * w$lo, ls = 100 * w$hi)]
# Hospitales ubicados en la macrorregión que registraron trombectomía, por año
hx <- merge(x[te == 1, .(cod = cod_hospital_trombectomia, anio)], HOSP[, .(cod, macrorregion_ubicacion)], by = "cod")
a5h <- hx[, .(hospitales_con_te = uniqueN(cod), te_realizadas = .N,
              hospitales_10mas = sum(table(cod) >= 10)), by = .(macrorregion = macrorregion_ubicacion, anio)]
a5h[, anio := as.character(anio)]
tot_h <- hx[, .(hospitales_con_te = uniqueN(cod), te_realizadas = .N,
                hospitales_10mas = NA_integer_, anio = "2019–2025"), by = .(macrorregion = macrorregion_ubicacion)]
a5h <- rbind(a5h, tot_h, use.names = TRUE)
a5 <- merge(a5, a5h, by = c("macrorregion", "anio"), all.x = TRUE)
for (v in c("hospitales_con_te", "te_realizadas")) a5[is.na(get(v)), (v) := 0L]
a5[is.na(hospitales_10mas) & anio != "2019–2025", hospitales_10mas := 0L]
a5[, macrorregion := factor(macrorregion, levels = MACROREG)]
a5[, orden := ifelse(anio == "2019–2025", "9999", anio)]; setorder(a5, macrorregion, orden); a5[, orden := NULL]
a5_centros <- data.table(macrorregion = MACROREG,
  centros_lista_minsal_2020 = sapply(MACROREG, function(m) sum(HOSP[macrorregion_ubicacion == m]$lista_minsal_2020)),
  servicios = sapply(MACROREG, function(m) sum(SS_MACROREG == m)))
fwrite(a5, RES("A5_trombectomia_por_macrorregion.csv")); fwrite(a5_centros, RES("A5_centros_lista_minsal.csv"))
print(a5_centros)

# ----------------------------------------------------------------------------
# A7. Cobertura GRD frente a egresos DEIS
# ----------------------------------------------------------------------------
# Hallazgos de la revisión de las bases DEIS (datos abiertos de egresos 2019–2025):
#   - No traen código ni nombre del establecimiento ni su tipo o complejidad; solo
#     PERTENENCIA (SNSS / no SNSS). No se pueden enlazar con GRD por establecimiento.
#   - Edad en tramos de 10 años (2021: 5 años): se usa ≥20 años en ambas fuentes.
#   - Registros con atributos enmascarados ("*") sin región, previsión ni edad (1,5–5% de I63).
#   - GRD no trae previsión: el lado GRD incluye a todos los pacientes de los hospitales GRD.
#   - La codificación de subtipo de ACV en DEIS difiere de GRD y entre regiones (Arica registra
#     sobre todo I67; Atacama, I64), por lo que el cociente GRD/DEIS con I63 supera 1 en casi
#     todas las regiones y no mide cobertura. Se informa igual (A7-original) para documentarlo.
#   Alternativa mínima (A7-alt): dentro de DEIS, proporción de egresos por ACV agudo
#   (I60–I64, excepto I63.6) de beneficiarios FONASA ≥20 años atendidos en establecimientos
#   que no pertenecen al SNSS (fuera del alcance de GRD por construcción), por macrozona y año.
#   No depende del subtipo codificado ni del enlace con GRD.
cat("\n== A7\n")
REG_COD <- c("Tarapacá" = "01", "Antofagasta" = "02", "Atacama" = "03", "Coquimbo" = "04",
  "Valparaíso" = "05", "O'Higgins" = "06", "Maule" = "07", "Biobío" = "08", "La Araucanía" = "09",
  "Los Lagos" = "10", "Aysén" = "11", "Magallanes" = "12", "Metropolitana" = "13", "Los Ríos" = "14",
  "Arica y Parinacota" = "15", "Ñuble" = "16")
REG_MACRO <- c("15" = "Norte", "01" = "Norte", "02" = "Norte", "03" = "Norte", "04" = "Norte",
  "05" = "Centro", "06" = "Centro", "07" = "Centro", "13" = "Metropolitana",
  "16" = "Sur", "08" = "Sur", "09" = "Sur", "14" = "Sur", "10" = "Sur", "11" = "Austral", "12" = "Austral")
stopifnot(all(d$region_res %in% names(REG_COD)))
leer_deis <- function(y) {
  f <- list.files(file.path(dir_deis, y), pattern = "\\.csv$", full.names = TRUE)
  stopifnot(length(f) == 1)
  enc <- if (y >= 2024) "UTF-8" else "Latin-1"
  z <- fread(f, sep = ";", colClasses = "character", encoding = enc, showProgress = FALSE)
  setnames(z, 1, "PERTENENCIA")
  n_filas <- nrow(z)
  z <- z[substr(DIAG1, 1, 3) %in% c("I60", "I61", "I62", "I63", "I64")]
  z[, .(anio = as.integer(y), n_filas_archivo = n_filas, PERTENENCIA, SEXO, GRUPO_EDAD,
        REGION_RESIDENCIA, PREVISION, DIAG1)]
}
de <- rbindlist(lapply(2019:2025, leer_deis))
de[, enmascarado := SEXO == "*" | REGION_RESIDENCIA == "*" | PREVISION == "*"]
# ≥20 años: tramos de 10 años (2019–2020, 2022–2025) y de 5 años (2021); se excluyen menores de 20
de[, edad20 := !grepl("^(\\*|menor|1 a 9|10 a 19|1 A 4|5 A 9|10 A 14|15 A 19|2 MESES|28 DIAS)",
                      GRUPO_EDAD, ignore.case = TRUE)]
de[, snss := grepl("^Pertenecientes", PERTENENCIA)]
de[, macrozona := REG_MACRO[REGION_RESIDENCIA]]
de[, d3 := substr(DIAG1, 1, 3)]
# Control de lectura
a7_lectura <- de[, .(filas_archivo = n_filas_archivo[1], acv_I60_I64 = .N, I63 = sum(d3 == "I63"),
                     I63_6 = sum(DIAG1 == "I636"), I64 = sum(d3 == "I64"),
                     enmascarados_I63 = sum(d3 == "I63" & enmascarado),
                     pct_enmascarados_I63 = 100 * sum(d3 == "I63" & enmascarado) / sum(d3 == "I63")), by = anio]
print(a7_lectura)
# A7-original: GRD (episodios ≥20 años) frente a DEIS (I63 sin I63.6, FONASA, ≥20 años)
x[, region_cod := REG_COD[region_res]]
x[, edad20 := ifelse(anio < 2025, !is.na(edad) & edad >= 20, TRUE)]   # 2025: la cohorte ya exige tramo ≥20
g7 <- x[edad20 == TRUE, .(grd = .N), by = .(region_cod, anio)]
d7 <- de[!enmascarado & edad20 & PREVISION == "1" & d3 == "I63" & DIAG1 != "I636",
         .(deis_I63_fonasa = .N), by = .(region_cod = REGION_RESIDENCIA, anio)]
d7b <- de[!enmascarado & edad20 & PREVISION == "1" & d3 %in% c("I63", "I64") & DIAG1 != "I636",
          .(deis_I63_I64_fonasa = .N), by = .(region_cod = REGION_RESIDENCIA, anio)]
a7o <- Reduce(function(a, b) merge(a, b, by = c("region_cod", "anio"), all = TRUE), list(g7, d7, d7b))
a7o <- a7o[region_cod %in% REG_COD]
a7o[, region := names(REG_COD)[match(region_cod, REG_COD)]][, macrozona := REG_MACRO[region_cod]]
a7o_tot <- a7o[, .(grd = sum(grd, na.rm = TRUE), deis_I63_fonasa = sum(deis_I63_fonasa, na.rm = TRUE),
                   deis_I63_I64_fonasa = sum(deis_I63_I64_fonasa, na.rm = TRUE)), by = .(region_cod, region, macrozona)]
a7o_tot[, `:=`(cociente_I63 = grd / deis_I63_fonasa, cociente_I63_I64 = grd / deis_I63_I64_fonasa)]
a7o_tot[, pct_I64_deis := 100 * (deis_I63_I64_fonasa - deis_I63_fonasa) / deis_I63_I64_fonasa]
setorder(a7o_tot, region_cod)
fwrite(a7o, RES("A7_original_grd_vs_deis_region_anio.csv")); fwrite(a7o_tot, RES("A7_original_grd_vs_deis_region.csv"))
print(a7o_tot)
# A7-alt: proporción de egresos por ACV agudo FONASA ≥20 en establecimientos no SNSS
z <- de[!enmascarado & edad20 & PREVISION == "1" & DIAG1 != "I636" & !is.na(macrozona)]
a7a <- rbind(z[, .(no_snss = sum(!snss), n = .N), by = .(macrozona, anio = as.character(anio))],
             z[, .(no_snss = sum(!snss), n = .N, anio = "2019–2025"), by = macrozona],
             z[, .(no_snss = sum(!snss), n = .N, macrozona = "Nacional"), by = .(anio = as.character(anio))],
             z[, .(no_snss = sum(!snss), n = .N, macrozona = "Nacional", anio = "2019–2025")], use.names = TRUE)
w <- wilson(a7a$no_snss, a7a$n); a7a[, `:=`(pct = 100 * w$p, li = 100 * w$lo, ls = 100 * w$hi)]
a7a[, macrozona := factor(macrozona, levels = c("Nacional", MACRO))]; setorder(a7a, macrozona, anio)
# Lo mismo solo con I63 (como control de sensibilidad al subtipo)
a7a63 <- z[d3 == "I63", .(no_snss = sum(!snss), n = .N), by = macrozona]
a7a63 <- rbind(a7a63, z[d3 == "I63", .(macrozona = "Nacional", no_snss = sum(!snss), n = .N)])
w <- wilson(a7a63$no_snss, a7a63$n); a7a63[, `:=`(pct = 100 * w$p, li = 100 * w$lo, ls = 100 * w$hi)]
# Por región (2019–2025)
a7r <- z[, .(no_snss = sum(!snss), n = .N), by = .(region_cod = REGION_RESIDENCIA, macrozona)]
w <- wilson(a7r$no_snss, a7r$n); a7r[, `:=`(pct = 100 * w$p, li = 100 * w$lo, ls = 100 * w$hi)]
a7r[, region := names(REG_COD)[match(region_cod, REG_COD)]]; setorder(a7r, region_cod)
# Tendencia de la fracción no SNSS (VPA, igual que A2), nacional y por macrozona
a7a_y <- a7a[anio != "2019–2025"][, .(macrozona, anio = as.integer(anio), eventos = no_snss, n)]
a7_vpa <- rbindlist(lapply(c("Nacional", MACRO), function(mz)
  cbind(data.table(macrozona = mz), vpa_fit(a7a_y[macrozona == mz]))))
fwrite(a7_lectura, RES("A7_lectura_deis.csv")); fwrite(a7a, RES("A7_alt_no_snss_macrozona_anio.csv"))
fwrite(a7a63, RES("A7_alt_no_snss_solo_I63.csv")); fwrite(a7r, RES("A7_alt_no_snss_region.csv"))
fwrite(a7_vpa, RES("A7_alt_no_snss_vpa.csv"))
print(a7a[anio == "2019–2025"]); print(a7_vpa)

# =============================================================================
# TABLAS (Word + CSV)
# =============================================================================
ft_style <- function(ft, size = 8) {
  ft <- font(ft, fontname = "Arial", part = "all"); ft <- fontsize(ft, size = size, part = "all")
  ft <- bold(ft, part = "header"); ft <- align(ft, j = -1, align = "center", part = "all")
  ft <- border_remove(ft)
  ft <- hline_top(ft, border = fp_border(width = 1), part = "header")
  ft <- hline_bottom(ft, border = fp_border(width = 0.75), part = "header")
  ft <- hline_bottom(ft, border = fp_border(width = 1), part = "body")
  padding(ft, padding.top = 1, padding.bottom = 1, part = "all")
}
caption <- function(ft, txt) set_caption(ft, caption = as_paragraph(as_chunk(txt,
  props = fp_text(font.family = "Arial", font.size = 9, bold = TRUE))))
notas <- function(ft, v) { ft <- add_footer_lines(ft, values = v)
  ft <- fontsize(ft, size = 7, part = "footer"); font(ft, fontname = "Arial", part = "footer") }
mk <- function(dt, titulo, pie, size = 8) {
  ft <- flextable(dt); ft <- ft_style(ft, size); ft <- caption(ft, titulo); ft <- notas(ft, pie)
  ft <- padding(ft, padding.left = 2, padding.right = 2, part = "all")
  ft <- autofit(ft, part = c("header", "body"))   # las notas al pie no fijan el ancho
  w <- dim(ft)$widths
  if (sum(w) > 9.2) ft <- width(ft, width = w * 9.2 / sum(w))   # página horizontal: ajusta y envuelve el texto
  ft }
TABS <- list()
guardar_tab <- function(dt, nombre, titulo, pie, size = 8) {
  fwrite(dt, file.path(out, "tablas", paste0(nombre, ".csv")), bom = TRUE)
  TABS[[nombre]] <<- mk(dt, titulo, pie, size)
}
lab_term <- function(t) {
  t <- sub("^grupo_edad", "Edad: ", t); t <- sub("^sexomujer", "Sexo: mujer", t)
  t <- sub("^anio_f", "Año: ", t); t <- sub("^charlson_cat", "Charlson: ", t)
  t <- sub("^centro_te", "Servicio con centro de trombectomía (sí)", t)
  t <- sub("^macroreg_ref", "Macrorregión: ", t); t <- gsub(">=", "≥", t)
  ifelse(grepl("^Edad: ", t), gsub("-", "–", t), t)
}
orc <- function(o) paste0(num(o$or, 2), " (", num(o$li, 2), "–", num(o$ls, 2), ")")

# --- Tabla A1: modelo de trombectomía
t_a1 <- function() {
  cols <- list(c("A1", "A1a"), c("A1", "A1b"), c("A1c", "A1a"), c("A1c", "A1b"))
  terms <- M$A1$or[modelo == "A1b", termino]
  tb <- data.table(Término = lab_term(terms))
  for (cc in cols) {
    o <- M[[cc[1]]]$or[modelo == cc[2]]
    tb[[paste(cc, collapse = "_")]] <- sapply(terms, function(tt) if (tt %in% o$termino) orc(o[termino == tt]) else "–")
  }
  re_txt <- function(k, i) { r <- M[[k]]$re[i]
    c(paste0(num(r$sigma2, 3), " (", num(r$sigma2_li, 3), "–", num(r$sigma2_ls, 3), ")"),
      paste0(num(r$mor, 2), " (", num(r$mor_li, 2), "–", num(r$mor_ls, 2), ")"),
      if (i == 2) paste0(num(100 * r$pcv, 0), "%") else "–",
      if (i == 2) pval(M[[k]]$p_lrt_centro) else "–",
      paste0(ent(M[[k]]$n), " / ", ent(M[[k]]$eventos)), r$metodo) }
  ex <- data.table(Término = c("Varianza entre servicios (IC 95% de perfil)", "OR mediana (IC 95%)",
                               "Varianza entre servicios explicada por centro_te", "Prueba de razón de verosimilitud, centro_te (p)",
                               "Episodios / trombectomías", "Estimación"))
  for (cc in cols) ex[[paste(cc, collapse = "_")]] <- re_txt(cc[1], if (cc[2] == "A1a") 1 else 2)
  tb <- rbind(tb, ex)
  setnames(tb, c("Término", "Principal: A1a", "Principal: A1b", "Sin traslado: A1c-a", "Sin traslado: A1c-b"))
  tb
}
guardar_tab(t_a1(), "TablaA1_modelo_trombectomia",
  "Tabla A1. Factores asociados a recibir trombectomía. Regresión logística multinivel (intercepto aleatorio por servicio de salud de residencia, 29 servicios).",
  c("OR ajustado (IC 95% de Wald). Referencias: <45 años, hombre, 2019, Charlson 0. A1a: sin covariable de servicio; A1b: más centro_te.",
    "centro_te = 1: el servicio de salud de residencia tiene un hospital público que ofrecía trombectomía en septiembre de 2020 según la lista oficial del Ministerio de Salud (8 servicios).",
    "Varianza explicada = 1 − σ²(A1b)/σ²(A1a). OR mediana = exp(0,6745·√(2σ²)). Sin ingresos por traslado: desenlace del egreso índice."))

# --- Tabla A1-S: servicios
t_ss <- ss_tab[, .(`Servicio de salud` = servicio_salud_res, Macrozona = macrozona,
  `Centro (lista 2020)` = ifelse(centro_te == 1, "Sí", "No"),
  `Trombectomías/episodios` = paste0(ent(trombectomias), "/", ent(episodios)),
  `% (IC 95%)` = fmt_ci(pct, li, ls, 2),
  `Efecto del servicio, A1a` = fmt_ci(or_ss_A1a, or_li_A1a, or_ls_A1a, 2),
  `Efecto del servicio, A1b` = fmt_ci(or_ss_A1b, or_li_A1b, or_ls_A1b, 2))]
guardar_tab(t_ss, "TablaA1S_servicios",
  "Tabla A1-S. Trombectomía por servicio de salud de residencia y efecto del servicio en los modelos A1a y A1b, 2019–2025.",
  c("% con IC 95% de Wilson. Efecto del servicio: exp(efecto aleatorio predicho) con IC 95% aproximado (varianza condicional); >1 indica más trombectomía que la esperada para un servicio promedio con igual edad, sexo, año y Charlson (y, en A1b, igual centro_te).",
    "Descriptivo; no corresponde a pruebas de hipótesis por servicio."), size = 7)

# --- Tabla A2: trombólisis total
celda <- function(e, n, p, l, u) paste0(ent(e), "/", ent(n), "; ", fmt_ci(p, l, u, 2))
t2 <- dcast(pr_tlt[, .(macrozona, anio, c = celda(eventos, n, pct, li, ls))], macrozona ~ anio, value.var = "c")
v <- vpa_tlt[, .(macrozona, VPA = ifelse(is.na(vpa), "no estimable", paste0(fmt_ci(vpa, li, ls), "; p ", pval(p))))]
t2 <- merge(t2, v, by = "macrozona"); t2[, macrozona := factor(macrozona, levels = c("Nacional", MACRO))]
setorder(t2, macrozona); setnames(t2, "macrozona", "Macrozona")
tt <- te_con_tl[, .(anio, c = paste0(ent(con_tl), "/", ent(n), "; ", fmt_ci(pct, li, ls, 1)))]
fila <- as.data.table(as.list(c(Macrozona = "Trombectomías con trombólisis registrada, n/N; % (IC 95%)",
  setNames(tt$c[tt$anio != "2019–2025"], tt$anio[tt$anio != "2019–2025"]),
  VPA = paste0("2019–2025: ", tt$c[tt$anio == "2019–2025"]))))
t2 <- rbind(t2[, lapply(.SD, as.character)], fila, use.names = TRUE)
guardar_tab(t2, "TablaA2_trombolisis_total",
  "Tabla A2. Proporción anual de episodios con trombólisis (cualquier 99.10, con o sin trombectomía) por macrozona de residencia y variación porcentual anual (VPA), 2019–2025.",
  c("Cada celda: episodios con 99.10/episodios; % (IC 95% de Wilson). VPA: Poisson o cuasi-Poisson (dispersión >1) con año continuo y offset log(episodios).",
    paste0("Heterogeneidad de la tendencia entre macrozonas (", vpa_tlt$macrozonas_het[1], "): p ", pval(vpa_tlt$p_heterogeneidad[1]), "."),
    "Última fila: porcentaje de episodios con trombectomía que tienen 99.10 registrado en algún egreso del episodio."), size = 6.5)

# --- Tabla A3: brecha
t3 <- a3_tot[, .(Año = ifelse(is.na(anio), "2019–2025", as.character(anio)),
  `Proporción metropolitana (%)` = ifelse(is.na(p_metro), "–", num(100 * p_metro, 2)),
  `Episodios fuera de la Metropolitana` = ent(episodios_fuera), `Trombectomías observadas` = ent(observadas),
  `Trombectomías esperadas` = num(esperadas, 0), `Brecha (esperadas − observadas)` = num(brecha, 0),
  `Brecha, % de las esperadas` = num(brecha_pct_esperadas, 0))]
guardar_tab(t3, "TablaA3_brecha",
  "Tabla A3. Brecha absoluta de trombectomías fuera de la macrozona Metropolitana frente a la proporción metropolitana de cada año, 2019–2025.",
  c("Esperadas = proporción metropolitana del año × episodios fuera de la Metropolitana. Escenario descriptivo, sin IC.",
    "El denominador es todo episodio de ACV isquémico, no los pacientes elegibles: la brecha se compara con la región de mayor acceso y no estima necesidad.",
    paste0("Por macrozona (2019–2025), brecha: ", paste0(a3_mzt$macrozona, " ", num(a3_mzt$brecha, 0), " (", ent(a3_mzt$observadas), " observadas de ", num(a3_mzt$esperadas, 0), " esperadas)", collapse = "; "), ".")))

# --- Tabla A4: cohorte cerrada
vcell <- function(e, v, l, u) ifelse(is.na(v), paste0("no estimable (", e, " eventos)"), paste0(fmt_ci(v, l, u), " [", ent(e), "]"))
t4 <- a4[, .(Desenlace = desenlace, Macrozona = as.character(macrozona),
  `Análisis principal, VPA (IC 95%) [eventos]` = vcell(eventos, vpa, li, ls),
  `Cohorte cerrada, VPA (IC 95%) [eventos]` = vcell(eventos_c, vpa_c, li_c, ls_c),
  `Dentro del IC principal` = ifelse(is.na(dentro_ic_principal), "–", ifelse(dentro_ic_principal, "Sí", "No")))]
guardar_tab(t4, "TablaA4_cohorte_cerrada",
  "Tabla A4. Variación porcentual anual (VPA) de la trombólisis total y de la trombectomía: análisis principal frente a la cohorte cerrada de hospitales, 2019–2025.",
  c(paste0("Cohorte cerrada: episodios cuyo egreso índice ocurrió en hospitales presentes en GRD desde 2019 (", a4_info$hospitales_cohorte,
           " hospitales con egresos de ACV; ", ent(a4_info$episodios), " episodios, ", num(a4_info$pct_episodios), "% del total). Se excluyen los hospitales que entraron a GRD desde 2023."),
    "Criterio: si la VPA de la cohorte cerrada queda dentro del IC del análisis principal, la tendencia no se debe a la entrada de hospitales.",
    "No estimable: <10 eventos en el período."))

# --- Tabla A5: macrorregiones
t5 <- a5[, .(Macrorregión = as.character(macrorregion), Año = anio,
  `Trombectomías/episodios (residentes)` = paste0(ent(trombectomias), "/", ent(episodios)),
  `% (IC 95%)` = fmt_ci(pct, li, ls, 2),
  `Hospitales de la macrorregión con ≥1 trombectomía` = as.character(hospitales_con_te),
  `Trombectomías realizadas en la macrorregión` = ent(te_realizadas))]
guardar_tab(t5, "TablaA5_macrorregiones",
  "Tabla A5. Trombectomía por macrorregión del Ministerio de Salud (2020) y año, 2019–2025.",
  c("Macrorregión según el servicio de salud de residencia (columnas 3–4) o de ubicación del hospital que realizó la trombectomía (columnas 5–6).",
    paste0("Meta de 2020: al menos un hospital con trombectomía por macrorregión. Centros de la lista oficial de septiembre de 2020 por macrorregión: ",
           paste0(a5_centros$macrorregion, " ", a5_centros$centros_lista_minsal_2020, collapse = "; "), ".")), size = 7)
o5 <- M$A5$or
t5m <- rbind(o5[, .(Término = lab_term(termino), `OR ajustado (IC 95%)` = orc(.SD))],
  data.table(Término = c("Prueba global de macrorregión (p)", "Varianza entre servicios, sin / con macrorregión",
                         "OR mediana, sin / con macrorregión", "Varianza entre servicios explicada por la macrorregión", "Episodios / eventos", "Estimación"),
             `OR ajustado (IC 95%)` = c(pval(M$A5$p_global),
    paste0(num(M$A5$re$sigma2[1], 3), " / ", num(M$A5$re$sigma2[2], 3)),
    paste0(num(M$A5$re$mor[1], 2), " / ", num(M$A5$re$mor[2], 2), " (", num(M$A5$re$mor_li[2], 2), "–", num(M$A5$re$mor_ls[2], 2), ")"),
    paste0(num(100 * M$A5$re$pcv[2], 0), "%"), paste0(ent(M$A5$n), " / ", ent(M$A5$eventos)), M$A5$re$metodo[2])))
guardar_tab(t5m, "TablaA5M_modelo_macrorregion",
  "Tabla A5-M. Factores asociados a recibir reperfusión (trombólisis y/o trombectomía) con macrorregión en lugar de macrozona. Regresión logística multinivel (sensibilidad).",
  c("Referencias: macrorregión Centro (6 servicios metropolitanos), <45 años, hombre, 2019, Charlson 0. Intercepto aleatorio por servicio de salud de residencia (29)."))

# --- Tabla A6: hospitales
t6 <- a6w[, c(list(Hospital = hospital, `Servicio de ubicación` = ss_ubicacion,
                   `Lista MINSAL 2020` = ifelse(lista_minsal_2020 == 1, "Sí", "No")),
              lapply(.SD, as.character), list(Total = ent(total), `% del total` = num(pct_nacional, 1))),
          .SDcols = as.character(2019:2025)]
guardar_tab(t6, "TablaA6_hospitales",
  "Tabla A6. Trombectomías (39.74) por hospital de realización y año. Red pública GRD, Chile, 2019–2025.",
  c("Hospital donde se registró el 39.74 en el episodio. Nombres según el sistema de códigos DEIS del Ministerio de Salud.",
    "Lista MINSAL 2020: hospitales públicos que ofrecían trombectomía en septiembre de 2020 (ref. 14)."), size = 7)

# --- Tabla A7
t7o <- a7o_tot[, .(Región = region, Macrozona = macrozona, `Episodios GRD` = ent(grd),
  `Egresos DEIS I63, FONASA` = ent(deis_I63_fonasa), `GRD/DEIS (I63)` = num(cociente_I63, 2),
  `Egresos DEIS I63–I64, FONASA` = ent(deis_I63_I64_fonasa), `GRD/DEIS (I63–I64)` = num(cociente_I63_I64, 2),
  `% I64 en DEIS` = num(pct_I64_deis, 0))]
guardar_tab(t7o, "TablaA7_original_GRD_vs_DEIS",
  "Tabla A7. Episodios de ACV isquémico en GRD frente a egresos DEIS de beneficiarios FONASA, por región de residencia, 2019–2025 (especificación original).",
  c("≥20 años en ambas fuentes; DEIS sin I63.6 ni registros enmascarados. GRD incluye todas las previsiones (la base no informa previsión).",
    "Un cociente >1 significa más episodios en GRD que egresos en todos los establecimientos del país: el cociente no mide cobertura porque el subtipo de ACV se codifica distinto en DEIS (p. ej., Arica registra sobre todo I67).",
    "Episodios GRD: traslados fusionados; DEIS cuenta egresos (un traslado suma dos)."), size = 7)
t7a <- dcast(a7a[, .(macrozona, anio, c = paste0(ent(no_snss), "/", ent(n), "; ", fmt_ci(pct, li, ls, 1)))],
             macrozona ~ anio, value.var = "c")
setcolorder(t7a, c("macrozona", as.character(2019:2025), "2019–2025"))
v7 <- a7_vpa[, .(macrozona, VPA = ifelse(is.na(vpa), "no estimable", fmt_ci(vpa, li, ls)))]
t7a <- merge(t7a, v7, by = "macrozona"); t7a[, macrozona := factor(macrozona, levels = c("Nacional", MACRO))]
setorder(t7a, macrozona); setnames(t7a, "macrozona", "Macrozona")
guardar_tab(t7a, "TablaA7alt_fuera_SNSS",
  "Tabla A7-alt. Egresos por ACV agudo (I60–I64) de beneficiarios FONASA ≥20 años atendidos en establecimientos que no pertenecen al SNSS, por macrozona de residencia y año, 2019–2025.",
  c("Cada celda: egresos fuera del SNSS/egresos; % (IC 95% de Wilson). Fuente: bases DEIS de egresos hospitalarios (datos abiertos). Excluye I63.6 y registros enmascarados.",
    "Estos egresos quedan fuera de GRD por construcción. No se puede medir la fracción en establecimientos del SNSS que no usan GRD (las bases DEIS no identifican el establecimiento).",
    paste0("Solo I63, 2019–2025: ", paste0(a7a63$macrozona, " ", num(a7a63$pct, 1), "%", collapse = "; "), ".")), size = 6.5)

doc <- read_docx()
doc <- body_add_par(doc, "Fase 5 — Tablas de los análisis complementarios (A1–A7)", style = "heading 1")
for (k in names(TABS)) { doc <- body_add_flextable(doc, TABS[[k]]); doc <- body_add_break(doc) }
doc <- body_end_section_landscape(doc)
print(doc, target = file.path(out, "tablas", "Tablas_fase5_A1_A7.docx"))

# =============================================================================
# A8. Figura 2 con marca de los servicios con centro (lista MINSAL 2020)
# =============================================================================
PAL <- c(Norte = "#2a78d6", Centro = "#eb6834", Metropolitana = "#1baf7a", Sur = "#eda100", Austral = "#e87ba4")
SHP <- c(Norte = 16, Centro = 17, Metropolitana = 15, Sur = 18, Austral = 21)
coma <- label_number(decimal.mark = ",", big.mark = ".", accuracy = 1)
tema <- theme_classic(base_size = 8, base_family = "sans") +
  theme(axis.line = element_line(linewidth = 0.3, colour = "grey30"),
        axis.ticks = element_line(linewidth = 0.3, colour = "grey30"), axis.text = element_text(colour = "grey15"),
        legend.position = "bottom", plot.margin = margin(4, 6, 4, 4))
guardar <- function(p, nombre, w_cm, h_cm) {
  ggsave(file.path(out, "figuras", paste0(nombre, ".tiff")), p, width = w_cm, height = h_cm,
         units = "cm", dpi = 600, compression = "lzw", bg = "white")
  ggsave(file.path(out, "figuras", paste0(nombre, ".pdf")), p, width = w_cm, height = h_cm,
         units = "cm", device = cairo_pdf, bg = "white")
  ggsave(file.path(out, "figuras", paste0(nombre, ".png")), p, width = w_cm, height = h_cm,
         units = "cm", dpi = 300, bg = "white")
}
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
f2 <- x[, .(eventos = sum(te), n = .N, centro = centro_te[1]), by = .(servicio_salud_res, macrozona)]
w <- wilson(f2$eventos, f2$n); f2[, `:=`(pct = 100 * w$p, li = 100 * w$lo, ls = 100 * w$hi)]
f2[, ss_lab := paste0(nombre_ss[servicio_salud_res], ifelse(centro == 1, " ◆", ""))]
setorder(f2, pct, n); f2[, ss_lab := factor(ss_lab, levels = ss_lab)]
f2[, etiqueta := paste0(ent(eventos), "/", ent(n))]
fwrite(f2, RES("figura2_trombectomia_por_servicio_centros.csv"))
stopifnot(sum(f2$eventos) == 1524, sum(f2$n) == 86091, sum(f2$centro) == 8)
nac_te <- 100 * mean(x$te); xmax <- max(f2$ls) * 1.02
p2 <- ggplot(f2, aes(pct, ss_lab)) +
  geom_vline(xintercept = nac_te, linetype = "22", colour = "grey45", linewidth = 0.4) +
  geom_errorbarh(aes(xmin = li, xmax = ls, colour = macrozona), height = 0, linewidth = 0.45) +
  geom_point(aes(colour = macrozona, shape = macrozona), size = 1.9, fill = "white", stroke = 0.7) +
  geom_text(aes(x = xmax + 0.25, label = etiqueta), hjust = 0, size = 2.2, colour = "grey30") +
  annotate("text", x = nac_te + 0.08, y = 1.2, label = paste0("Nacional ", num(nac_te, 1), "%"),
           hjust = 0, size = 2.3, colour = "grey30") +
  annotate("text", x = xmax + 0.25, y = nrow(f2) + 1, label = "n/N", hjust = 0, size = 2.2,
           fontface = "bold", colour = "grey30") +
  scale_colour_manual(values = PAL, breaks = MACRO, name = "Macrozona") +
  scale_shape_manual(values = SHP, breaks = MACRO, name = "Macrozona") +
  scale_x_continuous(labels = coma, breaks = seq(0, floor(xmax), 1), expand = expansion(mult = c(0.01, 0))) +
  coord_cartesian(xlim = c(0, xmax + 1.3), ylim = c(0.5, nrow(f2) + 1.3), clip = "off") +
  labs(x = "Episodios con trombectomía, 2019–2025 (%)", y = NULL,
       caption = "◆ Servicio con hospital público con trombectomía en 2020 (lista oficial del Ministerio de Salud)") +
  tema + suppressWarnings(theme(panel.grid.major.x = element_line(linewidth = 0.2, colour = "grey88"),
               axis.text.y = element_text(face = ifelse(f2$centro == 1, "bold", "plain")),
               legend.title = element_text(size = 7.5), legend.text = element_text(size = 7.5),
               plot.caption = element_text(size = 6.5, hjust = 0, colour = "grey25"),
               plot.caption.position = "plot"))
suppressWarnings(guardar(p2, "Figura2_trombectomia_servicio_centros", 14, 14.5))

# =============================================================================
# Cifras de apoyo para el texto (descriptivas, calculadas aquí para no transcribir a mano)
# =============================================================================
cif <- list()
cc <- x[, .(episodios = .N, te = sum(te)), by = centro_te]
cif$centro_pct_episodios <- 100 * cc[centro_te == 1, episodios] / nrow(x)
cif$centro_pct_te <- 100 * cc[centro_te == 1, te] / sum(x$te)
cif$te_pct_servicios_centro <- 100 * cc[centro_te == 1, te] / cc[centro_te == 1, episodios]
cif$te_pct_servicios_sin_centro <- 100 * cc[centro_te == 0, te] / cc[centro_te == 0, episodios]
cif$te_hosp_lista_pct <- 100 * sum(a6w[lista_minsal_2020 == 1, total]) / sum(a6w$total)
cif$hosp_fuera_lista_n <- nrow(a6w[lista_minsal_2020 == 0])
cif$hosp_fuera_lista_te <- sum(a6w[lista_minsal_2020 == 0, total])
cif$hosp_fuera_lista_10mas <- nrow(a6w[lista_minsal_2020 == 0 & total >= 10])
cif$top5_pct <- 100 * sum(a6w$total[1:5]) / sum(a6w$total)
cif$a3_brecha_total <- a3_tot[is.na(anio), brecha]; cif$a3_esperadas <- a3_tot[is.na(anio), esperadas]
cif$a3_observadas <- a3_tot[is.na(anio), observadas]
cif$a3_brecha_pct <- a3_tot[is.na(anio), brecha_pct_esperadas]
cif <- data.table(cifra = names(cif), valor = unlist(cif))
fwrite(cif, RES("cifras_texto.csv")); print(cif)
# Hospital de realización de las trombectomías de residentes de servicios sin centro propio
# (para describir las vías de derivación de los servicios atípicos)
der <- merge(x[te == 1 & centro_te == 0, .N, by = .(servicio_salud_res, cod = cod_hospital_trombectomia)],
             HOSP[, .(cod, hospital, ss_ubicacion)], by = "cod")
der[, pct := 100 * N / sum(N), by = servicio_salud_res]
setorder(der, servicio_salud_res, -N)
fwrite(der, RES("A1_derivacion_servicios_sin_centro.csv"))
print(der[servicio_salud_res %in% c("ARAUCO", "METROPOLITANO NORTE", "METROPOLITANO OCCIDENTE", "BIOBIO", "ÑUBLE", "TALCAHUANO")])

cat("\nListo. Salidas en:", normalizePath(out), "\n")
sessionInfo()
