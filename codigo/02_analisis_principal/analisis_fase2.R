# =============================================================================
# Reperfusión del ACV isquémico en la red pública chilena (GRD FONASA 2019–2025)
# Fase 2 — Análisis principal, sensibilidades, tablas y figuras
#
# Uso:   LANG=C.UTF-8 Rscript analisis_fase2.R <base_analitica_acv_2019_2025.csv> <dir_salida> [--reusar]
#        --reusar: usa los modelos ya guardados en <dir_salida>/resultados/resultados_fase2.rds
#        (los modelos multinivel con IC de perfil tardan ~40 min) y solo rehace tablas y figuras.
# Requiere: R >= 4.3, data.table, lme4, ggplot2, scales, officer, flextable
#
# Decisiones aplicadas (fase 1, D1–D9):
#   - Análisis principal: 86.091 episodios, desenlace `reperfusion` (episodio).
#   - Sensibilidad A (sin ingresos por traslado): traslado_ingreso == 0, `reperfusion_indice`.
#   - Sensibilidad B (D9): análisis de trombólisis sin episodios con subregistro_tl_hosp == 1.
# Análisis (solo tres):
#   (1) Proporciones anuales (solo trombólisis; trombectomía) por macrozona, IC 95% de Wilson.
#   (2) Tendencia 2019–2025: Poisson con año continuo y offset log(episodios) sobre
#       conteos anuales; cuasi-Poisson si la dispersión de Pearson > 1.
#       Variación porcentual anual (VPA) = 100·(exp(beta) − 1).
#       Series con < 10 eventos en el período: no se modelan.
#   (3) Logística multinivel (glmer, intercepto aleatorio por servicio de salud de
#       residencia, cuadratura de Gauss-Hermite adaptativa de 10 puntos):
#       reperfusión (cualquiera) ~ macrozona + grupo de edad + sexo + año + Charlson.
#       OR mediana (MOR) = exp(0,6745·sqrt(2·sigma²)).
# Letalidad, estada y outlier superior: solo descriptivos (Tabla 1).
# =============================================================================

suppressPackageStartupMessages({
  library(data.table); library(lme4); library(ggplot2); library(scales)
  library(officer); library(flextable)
})

if (!isTRUE(l10n_info()[["UTF-8"]]))
  stop("Ejecute el script en un locale UTF-8, p. ej.: LANG=C.UTF-8 Rscript analisis_fase2.R ...")
args <- commandArgs(trailingOnly = TRUE)
if (length(args) < 2) stop("Uso: Rscript analisis_fase2.R <base.csv> <dir_salida>")
f_in <- args[1]; out <- args[2]
dir.create(file.path(out, "tablas"), recursive = TRUE, showWarnings = FALSE)
dir.create(file.path(out, "figuras"), recursive = TRUE, showWarnings = FALSE)
dir.create(file.path(out, "resultados"), recursive = TRUE, showWarnings = FALSE)
set.seed(20261018)

# ----------------------------------------------------------------------------
# 0. Datos y factores
# ----------------------------------------------------------------------------
d <- fread(f_in, encoding = "UTF-8",
           colClasses = list(character = c("cod_hospital_indice", "cod_hospital_trombectomia",
                                           "grd_indice", "comuna_res")))
stopifnot(nrow(d) == 86091)

MACRO <- c("Norte", "Centro", "Metropolitana", "Sur", "Austral")
EDAD  <- c("<45", "45-54", "55-64", "65-74", "75-84", ">=85")
CHAR  <- c("0", "1", "2", ">=3")
REP   <- c("sin_reperfusion", "solo_trombolisis", "trombectomia")

prep <- function(x, outcome) {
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
  x
}

cohortes <- list(
  principal = prep(d, "reperfusion"),
  sin_traslado = prep(d[traslado_ingreso == 0], "reperfusion_indice"),
  d9_sin_subregistro = prep(d[subregistro_tl_hosp == 0], "reperfusion")
)
cat("Episodios por cohorte:", sapply(cohortes, nrow), "\n")
stopifnot(nrow(cohortes$sin_traslado) == 75244)

# ----------------------------------------------------------------------------
# Utilidades
# ----------------------------------------------------------------------------
wilson <- function(x, n, z = qnorm(0.975)) {
  p <- x / n; den <- 1 + z^2 / n
  c <- (p + z^2 / (2 * n)) / den
  h <- z * sqrt(p * (1 - p) / n + z^2 / (4 * n^2)) / den
  list(p = p, lo = pmax(0, c - h), hi = pmin(1, c + h))
}
# Formato chileno: coma decimal, punto de miles
num <- function(x, k = 1) ifelse(is.na(x), "–",
  sub("^-", "−", formatC(round(x, k), format = "f", digits = k, big.mark = ".", decimal.mark = ",")))
lab_edad <- function(e) gsub("-", "–", sub("^>=", "≥", e))
COH_LAB <- c(principal = "Análisis principal", sin_traslado = "Sin ingresos por traslado",
             d9_sin_subregistro = "D9: sin subregistro")
ent <- function(x) formatC(x, format = "d", big.mark = ".", decimal.mark = ",")
pval <- function(p) ifelse(is.na(p), "–", ifelse(p < 0.001, "<0,001", num(p, 3)))
OUTC <- c(tl = "Solo trombólisis", te = "Trombectomía")

# ----------------------------------------------------------------------------
# 1. Proporciones anuales con IC 95% (Wilson)
# ----------------------------------------------------------------------------
proporciones <- function(x) {
  res <- list()
  for (o in names(OUTC)) {
    a <- x[, .(eventos = sum(get(o)), n = .N), by = .(macrozona = as.character(macrozona), anio)]
    b <- x[, .(eventos = sum(get(o)), n = .N), by = .(anio)][, macrozona := "Nacional"]
    ab <- rbind(a, b, use.names = TRUE)
    w <- wilson(ab$eventos, ab$n)
    ab[, `:=`(desenlace = OUTC[[o]], pct = 100 * w$p, li = 100 * w$lo, ls = 100 * w$hi)]
    res[[o]] <- ab
  }
  r <- rbindlist(res)
  r[, macrozona := factor(macrozona, levels = c("Nacional", MACRO))]
  setorder(r, desenlace, macrozona, anio)
  r
}

# ----------------------------------------------------------------------------
# 2. Tendencia: Poisson (cuasi-Poisson si sobredispersión) sobre conteos anuales
# ----------------------------------------------------------------------------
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

tendencias <- function(prop) {
  res <- list()
  for (o in unique(prop$desenlace)) for (mz in levels(prop$macrozona)) {
    agg <- prop[desenlace == o & macrozona == mz]
    res[[paste(o, mz)]] <- cbind(data.table(desenlace = o, macrozona = mz), vpa_fit(agg))
  }
  r <- rbindlist(res)
  # Heterogeneidad de la tendencia entre macrozonas (interacción año × macrozona),
  # solo con las macrozonas estimables
  het <- list()
  for (o in unique(prop$desenlace)) {
    ok <- r[desenlace == o & macrozona != "Nacional" & !is.na(vpa), macrozona]
    agg <- prop[desenlace == o & macrozona %in% ok][, t := anio - 2019]
    agg[, macrozona := droplevels(macrozona)]
    m1 <- glm(eventos ~ macrozona + t + offset(log(n)), family = poisson, data = agg)
    m2 <- glm(eventos ~ macrozona * t + offset(log(n)), family = poisson, data = agg)
    phi <- sum(residuals(m2, type = "pearson")^2) / df.residual(m2)
    if (phi > 1) {
      m1 <- update(m1, family = quasipoisson); m2 <- update(m2, family = quasipoisson)
      p <- anova(m1, m2, test = "F")$`Pr(>F)`[2]
    } else p <- anova(m1, m2, test = "LRT")$`Pr(>Chi)`[2]
    het[[o]] <- data.table(desenlace = o, macrozonas = paste(ok, collapse = ", "), p_heterogeneidad = p)
  }
  list(vpa = r, heterogeneidad = rbindlist(het))
}

# ----------------------------------------------------------------------------
# 3. Logística multinivel
# ----------------------------------------------------------------------------
mor <- function(s2) exp(qnorm(0.75) * sqrt(2 * s2))
fit_glmm <- function(x, outcome = "rep_any") {
  ctrl <- glmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 2e5))
  # Todas las covariables son categóricas: se ajusta sobre patrones de covariables
  # agregados (eventos/n por celda). La verosimilitud binomial es la misma que con
  # datos individuales (difiere solo en una constante), con mucho menor tiempo de cálculo.
  ag <- x[, .(ev = sum(get(outcome)), n = .N),
          by = .(ss, macro_ref, grupo_edad, sexo, anio_f, charlson_cat)]
  ag[, no_ev := n - ev]
  f_full <- cbind(ev, no_ev) ~ macro_ref + grupo_edad + sexo + anio_f + charlson_cat + (1 | ss)
  f_ind  <- cbind(ev, no_ev) ~ grupo_edad + sexo + anio_f + charlson_cat + (1 | ss)
  f_null <- cbind(ev, no_ev) ~ 1 + (1 | ss)
  m  <- glmer(f_full, data = ag, family = binomial, nAGQ = 10, control = ctrl)
  mi <- glmer(f_ind,  data = ag, family = binomial, nAGQ = 10, control = ctrl)
  m0 <- glmer(f_null, data = ag, family = binomial, nAGQ = 10, control = ctrl)
  # OR (IC 95% de Wald)
  b <- fixef(m); se <- sqrt(diag(as.matrix(vcov(m))))
  or <- data.table(termino = names(b), or = exp(b), li = exp(b - 1.96 * se),
                   ls = exp(b + 1.96 * se), p = 2 * pnorm(-abs(b / se)))[termino != "(Intercept)"]
  # Varianza del efecto aleatorio con IC de perfil (escala sigma)
  ci_sig <- function(mm) {
    ci <- tryCatch(confint(mm, parm = "theta_", method = "profile", oldNames = FALSE),
                   error = function(e) matrix(NA, 1, 2))
    as.numeric(ci[1, ])
  }
  s <- sapply(list(nulo = m0, individual = mi, completo = m), function(mm) VarCorr(mm)$ss[1])
  cis <- lapply(list(nulo = m0, individual = mi, completo = m), ci_sig)
  re <- data.table(modelo = names(s), sigma2 = s,
                   sigma2_li = sapply(cis, `[`, 1)^2, sigma2_ls = sapply(cis, `[`, 2)^2)
  re[, `:=`(mor = mor(sigma2), mor_li = mor(sigma2_li), mor_ls = mor(sigma2_ls),
            icc = sigma2 / (sigma2 + pi^2 / 3))]
  re[, pcv_vs_individual := ifelse(modelo == "completo", 1 - sigma2 / s[["individual"]], NA)]
  # Prueba global de macrozona (razón de verosimilitud)
  p_macro <- anova(mi, m)$`Pr(>Chisq)`[2]
  list(modelo = m, or = or, re = re, p_macro = p_macro,
       n = nrow(x), n_ss = nlevels(droplevels(x$ss)), eventos = sum(x[[outcome]]),
       conv = m@optinfo$conv$lme4$messages)
}

# ----------------------------------------------------------------------------
# Ejecutar análisis
# ----------------------------------------------------------------------------
f_rds <- file.path(out, "resultados", "resultados_fase2.rds")
REUSAR <- "--reusar" %in% args && file.exists(f_rds)
R <- if (REUSAR) readRDS(f_rds) else list()
if (REUSAR) cat("Reutilizando resultados guardados en", f_rds, "\n")
for (k in setdiff(names(cohortes), names(R))) {
  cat("\n== Cohorte:", k, "==\n")
  x <- cohortes[[k]]
  pr <- proporciones(x)
  tr <- tendencias(pr)
  cat("Ajustando modelo multinivel...\n")
  gm <- fit_glmm(x)
  if (length(gm$conv)) cat("Aviso de convergencia:", gm$conv, "\n")
  R[[k]] <- list(prop = pr, tend = tr, glmm = gm)
  fwrite(pr, file.path(out, "resultados", paste0("proporciones_", k, ".csv")))
  fwrite(tr$vpa, file.path(out, "resultados", paste0("tendencia_vpa_", k, ".csv")))
  fwrite(tr$heterogeneidad, file.path(out, "resultados", paste0("tendencia_heterogeneidad_", k, ".csv")))
  fwrite(gm$or, file.path(out, "resultados", paste0("glmm_or_", k, ".csv")))
  fwrite(gm$re, file.path(out, "resultados", paste0("glmm_efecto_aleatorio_", k, ".csv")))
}
# En la sensibilidad D9 solo se interpretan los resultados que incluyen trombólisis
# (solo trombólisis y reperfusión total); la trombectomía no se ve afectada por D9.

# Reperfusión total: tendencia global (para el texto)
vpa_total <- rbindlist(lapply(names(cohortes), function(k) {
  agg <- cohortes[[k]][, .(eventos = sum(rep_any), n = .N), by = anio]
  cbind(data.table(cohorte = k), vpa_fit(agg))
}))
fwrite(vpa_total, file.path(out, "resultados", "tendencia_vpa_reperfusion_total.csv"))
if (!REUSAR) saveRDS(lapply(R, function(r) { r$glmm$modelo <- NULL; r }), f_rds)

# =============================================================================
# TABLAS (Word, formato revista)
# =============================================================================
x <- cohortes$principal
grp <- c(REP, "total")
GRP_LAB <- c(sin_reperfusion = "Sin reperfusión", solo_trombolisis = "Solo trombólisis",
             trombectomia = "Trombectomía", total = "Total")
subgrupo <- function(g) if (g == "total") x else x[rep_cat == g]

n_pct <- function(cond_fun) sapply(grp, function(g) {
  s <- subgrupo(g); k <- sum(cond_fun(s)); paste0(ent(k), " (", num(100 * k / nrow(s)), ")")
})
med_iqr <- function(v) sapply(grp, function(g) {
  s <- subgrupo(g)[[v]]; s <- s[!is.na(s)]
  q <- quantile(s, c(.5, .25, .75), type = 7)
  paste0(num(q[1], 0), " (", num(q[2], 0), "–", num(q[3], 0), ")")
})

rows <- list()
add <- function(lab, vals, nivel = 0) rows[[length(rows) + 1]] <<-
  c(Variable = paste0(strrep("   ", nivel), lab), setNames(as.character(vals), grp))
add("Episodios, n (% de la fila)", sapply(grp, function(g) {
  s <- nrow(subgrupo(g)); paste0(ent(s), " (", num(100 * s / nrow(x)), ")") }))
add("Edad, años, mediana (RIC)ᵃ", med_iqr("edad"))
add("Grupo de edad, años, n (%)", rep("", 4))
for (e in EDAD) add(lab_edad(e), n_pct(function(s) s$grupo_edad == e), 1)
add("Mujer, n (%)", n_pct(function(s) s$sexo == "mujer"))
add("Índice de Charlson, n (%)ᵇ", rep("", 4))
for (cc in CHAR) add(sub("^>=", "≥", cc), n_pct(function(s) s$charlson_cat == cc), 1)
add("Macrozona de residencia, n (%)", rep("", 4))
for (mz in MACRO) add(mz, n_pct(function(s) s$macrozona == mz), 1)
add("Ingreso por traslado desde otro hospital, n (%)", n_pct(function(s) s$traslado_ingreso == 1))
add("Episodio con más de un egreso, n (%)ᶜ", n_pct(function(s) s$n_egresos_episodio > 1))
add("Desenlaces hospitalarios (descriptivos)", rep("", 4))
add("Letalidad intrahospitalaria, n (%)", n_pct(function(s) s$fallecido == 1), 1)
add("Estada del episodio, días, mediana (RIC)", med_iqr("estada_episodio"), 1)
add("Outlier superior de estada, n (%)ᵈ", n_pct(function(s) s$outlier_sup == 1), 1)
t1 <- as.data.table(do.call(rbind, rows))
setnames(t1, c("Variable", unname(GRP_LAB[grp])))
fwrite(t1, file.path(out, "tablas", "tabla1.csv"))

# Tabla 2: OR ajustados (modelo principal) + reperfusión cruda por categoría
gm <- R$principal$glmm
or <- gm$or
crude <- function(var, lev) { s <- x[get(var) == lev]
  paste0(ent(sum(s$rep_any)), "/", ent(nrow(s)), " (", num(100 * mean(s$rep_any)), ")") }
or_txt <- function(term) { r <- or[termino == term]
  paste0(num(r$or, 2), " (", num(r$li, 2), "–", num(r$ls, 2), ")") }
t2rows <- list()
add2 <- function(lab, cr, o, nivel = 1) t2rows[[length(t2rows) + 1]] <<-
  c(Variable = paste0(strrep("   ", nivel), lab), Cruda = cr, OR = o)
add2("Macrozona de residencia", "", "", 0)
for (mz in c("Metropolitana", setdiff(MACRO, "Metropolitana")))
  add2(mz, crude("macrozona", mz), if (mz == "Metropolitana") "1 (ref.)" else or_txt(paste0("macro_ref", mz)))
add2("Grupo de edad, años", "", "", 0)
for (e in EDAD) add2(lab_edad(e), crude("grupo_edad", e),
                     if (e == "<45") "1 (ref.)" else or_txt(paste0("grupo_edad", e)))
add2("Sexo", "", "", 0)
add2("Hombre", crude("sexo", "hombre"), "1 (ref.)")
add2("Mujer", crude("sexo", "mujer"), or_txt("sexomujer"))
add2("Año de egreso", "", "", 0)
for (a in 2019:2025) add2(a, crude("anio", a), if (a == 2019) "1 (ref.)" else or_txt(paste0("anio_f", a)))
add2("Índice de Charlson", "", "", 0)
for (cc in CHAR) add2(sub("^>=", "≥", cc), crude("charlson_cat", cc),
                      if (cc == "0") "1 (ref.)" else or_txt(paste0("charlson_cat", cc)))
t2 <- as.data.table(do.call(rbind, t2rows))
setnames(t2, c("Variable", "Reperfusión, n/N (%)", "OR ajustado (IC 95%)"))
fwrite(t2, file.path(out, "tablas", "tabla2.csv"))

re <- gm$re
rc <- re[modelo == "completo"]; ri <- re[modelo == "individual"]; r0 <- re[modelo == "nulo"]

# ---- Formato flextable ----
ft_style <- function(ft, ncol_num) {
  ft <- font(ft, fontname = "Arial", part = "all")
  ft <- fontsize(ft, size = 9, part = "all")
  ft <- bold(ft, part = "header")
  ft <- align(ft, j = 2:ncol_num, align = "center", part = "all")
  ft <- border_remove(ft)
  ft <- hline_top(ft, border = fp_border(width = 1), part = "header")
  ft <- hline_bottom(ft, border = fp_border(width = 0.75), part = "header")
  ft <- hline_bottom(ft, border = fp_border(width = 1), part = "body")
  ft <- padding(ft, padding.top = 1, padding.bottom = 1, part = "all")
  ft
}
bold_headers <- function(ft, df) {
  i <- which(!grepl("^ ", df[[1]]) & apply(df[, -1, with = FALSE], 1, function(r) all(r == "")))
  if (length(i)) ft <- bold(ft, i = i, j = 1)
  ft
}

ft1 <- flextable(t1)
ft1 <- ft_style(ft1, 5); ft1 <- bold_headers(ft1, t1)
ft1 <- width(ft1, j = 1, width = 2.6); ft1 <- width(ft1, j = 2:5, width = 1.05)
ft1 <- add_footer_lines(ft1, values = c(
  "Porcentajes por columna, salvo en la primera fila. RIC: rango intercuartílico. Trombectomía: con o sin trombólisis.",
  "ᵃ Episodios 2019–2024 (n = 70.810); la base 2025 solo informa el tramo de edad.",
  "ᵇ Charlson (Quan 2005) con diagnósticos secundarios del egreso índice, sin enfermedad cerebrovascular ni hemiplejia.",
  "ᶜ Egresos del mismo paciente en hospitales distintos fusionados en un episodio (traslado).",
  "ᵈ Estada del egreso índice > P75 + 1,5·RIC de su GRD en el año (aproximación a la norma IR-GRD).",
  "Letalidad, estada y outlier se presentan solo como descripción; no estiman el efecto de la reperfusión."))
ft1 <- fontsize(ft1, size = 8, part = "footer"); ft1 <- font(ft1, fontname = "Arial", part = "footer")
ft1 <- set_caption(ft1, caption = as_paragraph(as_chunk(
  "Tabla 1. Características y desenlaces hospitalarios de los episodios de ACV isquémico según terapia de reperfusión. Red pública GRD, Chile, 2019–2025.",
  props = fp_text(font.family = "Arial", font.size = 10, bold = TRUE))))

ft2 <- flextable(t2)
ft2 <- ft_style(ft2, 3); ft2 <- bold_headers(ft2, t2)
ft2 <- width(ft2, j = 1, width = 2.2); ft2 <- width(ft2, j = 2:3, width = 1.8)
ft2 <- add_footer_lines(ft2, values = c(
  paste0("Regresión logística multinivel (intercepto aleatorio por servicio de salud de residencia; ",
         ent(gm$n), " episodios, ", gm$n_ss, " servicios de salud). Desenlace: trombólisis y/o trombectomía. ",
         "Todas las variables de la tabla se incluyeron en el mismo modelo."),
  paste0("Varianza entre servicios de salud: ", num(rc$sigma2, 3), " (IC 95% ", num(rc$sigma2_li, 3), "–", num(rc$sigma2_ls, 3),
         "); OR mediana ", num(rc$mor, 2), " (IC 95% ", num(rc$mor_li, 2), "–", num(rc$mor_ls, 2), "). ",
         "Sin macrozona, OR mediana ", num(ri$mor, 2), "; la macrozona explica el ",
         num(100 * rc$pcv_vs_individual, 0), "% de la varianza entre servicios. ",
         "Prueba global de macrozona: p ", ifelse(gm$p_macro < 0.001, "<0,001", paste("=", num(gm$p_macro, 3))), "."),
  "OR: odds ratio. IC: intervalo de confianza. ref.: categoría de referencia."))
ft2 <- fontsize(ft2, size = 8, part = "footer"); ft2 <- font(ft2, fontname = "Arial", part = "footer")
ft2 <- set_caption(ft2, caption = as_paragraph(as_chunk(
  "Tabla 2. Factores asociados a recibir terapia de reperfusión en el ACV isquémico. Regresión logística multinivel. Red pública GRD, Chile, 2019–2025.",
  props = fp_text(font.family = "Arial", font.size = 10, bold = TRUE))))

doc <- read_docx()
doc <- body_add_flextable(doc, ft1)
doc <- body_add_break(doc)
doc <- body_add_flextable(doc, ft2)
print(doc, target = file.path(out, "tablas", "Tablas_1_2.docx"))

# ---- Material suplementario ----
fmt_ci <- function(p, l, u, k = 1) paste0(num(p, k), " (", num(l, k), "–", num(u, k), ")")
supl_prop <- function(pr, titulo, outcomes = names(OUTC)) {
  w <- pr[desenlace %in% OUTC[outcomes]]
  w[, celda := paste0(ent(eventos), "/", ent(n), "; ", fmt_ci(pct, li, ls, 2))]
  t <- dcast(w, desenlace + macrozona ~ anio, value.var = "celda")
  setnames(t, c("desenlace", "macrozona"), c("Desenlace", "Macrozona"))
  ft <- flextable(t); ft <- ft_style(ft, ncol(t)); ft <- fontsize(ft, size = 7, part = "all")
  ft <- merge_v(ft, j = 1); ft <- valign(ft, j = 1, valign = "top")
  ft <- set_caption(ft, caption = as_paragraph(as_chunk(titulo,
          props = fp_text(font.family = "Arial", font.size = 9, bold = TRUE))))
  ft <- add_footer_lines(ft, "Cada celda: eventos/episodios; % (IC 95% de Wilson).")
  ft <- fontsize(ft, size = 7, part = "footer")
  autofit(ft)
}
vpa_cell <- function(r) ifelse(is.na(r$vpa), "no estimable",
  paste0(fmt_ci(r$vpa, r$li, r$ls, 1), "; p ", ifelse(r$p < 0.001, "<0,001", paste("=", num(r$p, 3)))))
vpa_tab <- rbindlist(lapply(c("principal", "sin_traslado", "d9_sin_subregistro"), function(k) {
  v <- copy(R[[k]]$tend$vpa); v[, cohorte := k]; v[, celda := vpa_cell(v)]; v }))
vpa_tab <- vpa_tab[!(cohorte == "d9_sin_subregistro" & desenlace == "Trombectomía")]
vt <- dcast(vpa_tab, desenlace + macrozona ~ cohorte, value.var = "celda")
setcolorder(vt, c("desenlace", "macrozona", "principal", "sin_traslado", "d9_sin_subregistro"))
vt[, macrozona := factor(macrozona, levels = c("Nacional", MACRO))]; setorder(vt, desenlace, macrozona)
vt[is.na(d9_sin_subregistro), d9_sin_subregistro := "no aplica"]
setnames(vt, c("Desenlace", "Macrozona", "Análisis principal", "Sin ingresos por traslado", "D9: sin subregistro"))
het_txt <- paste(sapply(c("principal", "sin_traslado", "d9_sin_subregistro"), function(k) {
  h <- R[[k]]$tend$heterogeneidad
  if (k == "d9_sin_subregistro") h <- h[desenlace == "Solo trombólisis"]
  paste0(COH_LAB[[k]], ": ", paste0(h$desenlace, " p ", pval(h$p_heterogeneidad), collapse = "; "))
}), collapse = ". ")
ftv <- flextable(vt); ftv <- ft_style(ftv, 5); ftv <- fontsize(ftv, size = 8, part = "all")
ftv <- merge_v(ftv, j = 1); ftv <- valign(ftv, j = 1, valign = "top")
ftv <- set_caption(ftv, caption = as_paragraph(as_chunk(
  "Tabla S2. Variación porcentual anual (IC 95%) de la proporción de solo trombólisis y de trombectomía, 2019–2025. Regresión de Poisson (año continuo, offset log de episodios).",
  props = fp_text(font.family = "Arial", font.size = 9, bold = TRUE))))
ftv <- add_footer_lines(ftv, c(
  "Cuasi-Poisson cuando la dispersión de Pearson fue >1. No estimable: <10 eventos en el período.",
  paste0("Heterogeneidad de la tendencia entre macrozonas (interacción año × macrozona) — ", het_txt),
  paste0("Reperfusión total, VPA nacional: ", paste0(COH_LAB[vpa_total$cohorte], " ", fmt_ci(vpa_total$vpa, vpa_total$li, vpa_total$ls), collapse = "; "), "."),
  "Sin ingresos por traslado: usa el desenlace del egreso índice. D9: excluye hospital-años con probable subregistro de 99.10."))
ftv <- fontsize(ftv, size = 7, part = "footer"); ftv <- autofit(ftv)

or_tab <- rbindlist(lapply(names(R), function(k) {
  o <- copy(R[[k]]$glmm$or); o[, cohorte := k]
  o[, celda := paste0(num(or, 2), " (", num(li, 2), "–", num(ls, 2), ")")]; o }))
ot <- dcast(or_tab, termino ~ cohorte, value.var = "celda")
ot <- ot[match(or$termino, ot$termino)]
lab_term <- function(t) {
  t <- sub("^macro_ref", "Macrozona: ", t); t <- sub("^grupo_edad", "Edad: ", t)
  t <- sub("^sexomujer", "Sexo: mujer", t); t <- sub("^anio_f", "Año: ", t)
  t <- sub("^charlson_cat", "Charlson: ", t); t <- gsub(">=", "≥", t)
  ifelse(grepl("^Edad: ", t), gsub("-", "–", t), t)
}
ot[, termino := lab_term(termino)]
setcolorder(ot, c("termino", "principal", "sin_traslado", "d9_sin_subregistro"))
re_row <- function(k) { r <- R[[k]]$glmm$re[modelo == "completo"]
  paste0(num(r$sigma2, 3), " (", num(r$sigma2_li, 3), "–", num(r$sigma2_ls, 3), ")") }
mor_row <- function(k) { r <- R[[k]]$glmm$re[modelo == "completo"]
  paste0(num(r$mor, 2), " (", num(r$mor_li, 2), "–", num(r$mor_ls, 2), ")") }
mor_i <- function(k) num(R[[k]]$glmm$re[modelo == "individual"]$mor, 2)
mor_0 <- function(k) num(R[[k]]$glmm$re[modelo == "nulo"]$mor, 2)
ks <- c("principal", "sin_traslado", "d9_sin_subregistro")
extra <- data.table(termino = c("Varianza entre servicios de salud (IC 95%)", "OR mediana, modelo completo (IC 95%)",
                                "OR mediana, sin macrozona", "OR mediana, modelo nulo",
                                "Episodios / eventos", "Servicios de salud"),
  principal = NA_character_, sin_traslado = NA_character_, d9_sin_subregistro = NA_character_)
for (k in ks) extra[[k]] <- c(re_row(k), mor_row(k), mor_i(k), mor_0(k),
  paste0(ent(R[[k]]$glmm$n), " / ", ent(R[[k]]$glmm$eventos)), as.character(R[[k]]$glmm$n_ss))
ot <- rbind(ot, extra)
setnames(ot, c("Término", "Análisis principal", "Sin ingresos por traslado", "D9: sin subregistro"))
fto <- flextable(ot); fto <- ft_style(fto, 4); fto <- fontsize(fto, size = 8, part = "all")
fto <- set_caption(fto, caption = as_paragraph(as_chunk(
  "Tabla S3. OR ajustados (IC 95%) de recibir reperfusión (trombólisis y/o trombectomía). Modelo multinivel principal y análisis de sensibilidad.",
  props = fp_text(font.family = "Arial", font.size = 9, bold = TRUE))))
fto <- add_footer_lines(fto, "Referencias: Metropolitana, <45 años, hombre, 2019, Charlson 0. IC de la varianza por perfil de verosimilitud.")
fto <- fontsize(fto, size = 7, part = "footer"); fto <- autofit(fto)

sdoc <- read_docx()
sdoc <- body_add_par(sdoc, "Material suplementario — Fase 2", style = "heading 1")
sdoc <- body_add_flextable(sdoc, supl_prop(R$principal$prop,
  "Tabla S1. Proporción anual de solo trombólisis y de trombectomía por macrozona de residencia. Análisis principal."))
sdoc <- body_add_break(sdoc)
sdoc <- body_add_flextable(sdoc, ftv)
sdoc <- body_add_break(sdoc)
sdoc <- body_add_flextable(sdoc, fto)
sdoc <- body_add_break(sdoc)
sdoc <- body_add_flextable(sdoc, supl_prop(R$sin_traslado$prop,
  "Tabla S4. Proporción anual por macrozona. Sensibilidad: sin ingresos por traslado (desenlace del egreso índice)."))
sdoc <- body_add_break(sdoc)
sdoc <- body_add_flextable(sdoc, supl_prop(R$d9_sin_subregistro$prop,
  "Tabla S5. Proporción anual de solo trombólisis por macrozona. Sensibilidad D9: sin hospital-años con probable subregistro de 99.10.",
  outcomes = "tl"))
sdoc <- body_end_section_landscape(sdoc)
print(sdoc, target = file.path(out, "tablas", "Material_suplementario.docx"))

# =============================================================================
# FIGURAS
# =============================================================================
# Paleta categórica validada (CVD) + forma de marcador como codificación secundaria
PAL <- c(Norte = "#2a78d6", Centro = "#eb6834", Metropolitana = "#1baf7a",
         Sur = "#eda100", Austral = "#e87ba4")
SHP <- c(Norte = 16, Centro = 17, Metropolitana = 15, Sur = 18, Austral = 21)
coma <- label_number(decimal.mark = ",", big.mark = ".", accuracy = 1)
coma1 <- label_number(decimal.mark = ",", big.mark = ".", accuracy = 0.1)
tema <- theme_classic(base_size = 8, base_family = "sans") +
  theme(strip.background = element_blank(), strip.text = element_text(face = "bold", size = 8),
        axis.line = element_line(linewidth = 0.3, colour = "grey30"),
        axis.ticks = element_line(linewidth = 0.3, colour = "grey30"),
        axis.text = element_text(colour = "grey15"),
        panel.grid.major.y = element_line(linewidth = 0.2, colour = "grey88"),
        legend.position = "bottom", legend.title = element_blank(),
        plot.margin = margin(4, 6, 4, 4))
guardar <- function(p, nombre, w_cm, h_cm) {
  ggsave(file.path(out, "figuras", paste0(nombre, ".tiff")), p, width = w_cm, height = h_cm,
         units = "cm", dpi = 600, compression = "lzw", bg = "white")
  ggsave(file.path(out, "figuras", paste0(nombre, ".pdf")), p, width = w_cm, height = h_cm,
         units = "cm", device = cairo_pdf, bg = "white")
  ggsave(file.path(out, "figuras", paste0(nombre, ".png")), p, width = w_cm, height = h_cm,
         units = "cm", dpi = 300, bg = "white")
}

# Figura 1: proporción anual por macrozona (pequeños múltiplos), referencia nacional
pr <- R$principal$prop
f1 <- pr[macrozona != "Nacional"]; f1[, macrozona := factor(macrozona, levels = MACRO)]
nac <- pr[macrozona == "Nacional", .(desenlace, anio, pct)]
nac <- nac[, .(macrozona = factor(MACRO, levels = MACRO)), by = .(desenlace, anio, pct)]
f1[, desenlace := factor(desenlace, levels = OUTC)]; nac[, desenlace := factor(desenlace, levels = OUTC)]
p1 <- ggplot(f1, aes(anio, pct)) +
  geom_line(data = nac, aes(group = 1, linetype = "Nacional"), colour = "grey45", linewidth = 0.4) +
  geom_errorbar(aes(ymin = li, ymax = ls, colour = macrozona), width = 0, linewidth = 0.35, alpha = 0.7) +
  geom_line(aes(colour = macrozona), linewidth = 0.5) +
  geom_point(aes(colour = macrozona, shape = macrozona), size = 1.3, fill = "white", stroke = 0.6) +
  facet_grid(desenlace ~ macrozona, scales = "free_y", switch = "y") +
  scale_colour_manual(values = PAL, guide = "none") + scale_shape_manual(values = SHP, guide = "none") +
  scale_linetype_manual(values = c(Nacional = "22"), name = NULL) +
  scale_x_continuous(breaks = c(2019, 2022, 2025), expand = expansion(add = 0.4)) +
  scale_y_continuous(labels = coma, expand = expansion(mult = c(0, 0.05)), limits = c(0, NA)) +
  labs(x = "Año de egreso", y = "Episodios (%)") +
  tema + theme(strip.placement = "outside", panel.spacing.x = unit(3, "mm"),
               legend.position = "bottom", legend.key.width = unit(8, "mm"))
guardar(p1, "Figura1_proporcion_anual_macrozona", 17, 9.5)

# Figura 2: trombectomía por servicio de salud de residencia (2019–2025)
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
f2 <- x[, .(eventos = sum(te), n = .N), by = .(servicio_salud_res, macrozona)]
w <- wilson(f2$eventos, f2$n); f2[, `:=`(pct = 100 * w$p, li = 100 * w$lo, ls = 100 * w$hi)]
f2[, ss_lab := nombre_ss[servicio_salud_res]]
setorder(f2, pct, n)
f2[, ss_lab := factor(ss_lab, levels = ss_lab)]
f2[, etiqueta := paste0(ent(eventos), "/", ent(n))]
fwrite(f2, file.path(out, "resultados", "figura2_trombectomia_por_servicio.csv"))
nac_te <- 100 * mean(x$te)
xmax <- max(f2$ls) * 1.02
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
  labs(x = "Episodios con trombectomía, 2019–2025 (%)", y = NULL) +
  tema + theme(panel.grid.major.y = element_blank(), panel.grid.major.x = element_line(linewidth = 0.2, colour = "grey88"),
               legend.position = "bottom", legend.title = element_text(size = 7.5), legend.text = element_text(size = 7.5))
guardar(p2, "Figura2_trombectomia_servicio_salud", 14, 14)

cat("\nListo. Salidas en:", normalizePath(out), "\n")
sessionInfo()
