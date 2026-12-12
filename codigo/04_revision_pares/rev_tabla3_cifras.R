# =============================================================================
# Revisión RChNP — Punto 3 (Tabla 3, servicios atípicos) y Punto 4 (cifras de apoyo a–c)
# Uso: LANG=C.UTF-8 Rscript rev_tabla3_cifras.R <base_analitica.csv> <dir_scripts> <dir_salida> \
#        <dir_fase2_resultados> [<dir_mor>]
#   <dir_mor>: salida de rev_mor.R (mor_cuatro_modelos.csv); si existe, sus cifras se agregan al texto.
# Todo es descriptivo y usa las mismas definiciones de las fases 2 y 5 (rev_comun.R).
# =============================================================================
args <- commandArgs(trailingOnly = TRUE)
f_in <- args[1]; dir_s <- args[2]; out <- args[3]; dir_f2 <- args[4]
dir_mor <- if (length(args) >= 5) args[5] else NA
f_4d <- if (length(args) >= 6) args[6] else NA   # cifras_4d_I64_I65_I66.csv (corrida sobre las bases GRD completas)
dir.create(out, recursive = TRUE, showWarnings = FALSE)
source(file.path(dir_s, "rev_comun.R"))
suppressPackageStartupMessages({ library(officer); library(flextable); library(lme4) })
pct_ci <- function(e, n, k = 1) { w <- wilson(e, n); fmt_ci(100 * w$p, 100 * w$lo, 100 * w$hi, k) }

# =============================================================================
# Punto 3. Tabla 3
# =============================================================================
# S9 (fase 5, Tabla A1-S): trombectomías/episodios por servicio y efecto del servicio (A1a, A1b)
ss_tab <- x[, .(centro_te = centro_te[1], episodios = .N, trombectomias = sum(te)), by = servicio_salud_res]
w <- wilson(ss_tab$trombectomias, ss_tab$episodios)
ss_tab[, `:=`(pct = 100 * w$p, li = 100 * w$lo, ls = 100 * w$hi)]
# Efecto del servicio en A1b (misma especificación y método que la fase 5; sin perfil, que no lo afecta)
ag <- x[, .(ev = sum(te), n = .N), by = .(ss, centro_te, grupo_edad, sexo, anio_f, charlson_cat)][, no_ev := n - ev]
mb <- glmer(cbind(ev, no_ev) ~ centro_te + grupo_edad + sexo + anio_f + charlson_cat + (1 | ss), data = ag,
            family = binomial, nAGQ = 10,
            control = glmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 2e5)))
stopifnot(length(mb@optinfo$conv$lme4$messages) == 0)
re <- ranef(mb, condVar = TRUE)$ss; sdv <- sqrt(as.numeric(attr(re, "postVar")))
bl <- data.table(servicio_salud_res = rownames(re), ef_A1b = exp(re[, 1]),
                 ef_li = exp(re[, 1] - 1.96 * sdv), ef_ls = exp(re[, 1] + 1.96 * sdv))
ss_tab <- merge(ss_tab, bl, by = "servicio_salud_res")

# S10 (fase 5): hospital de realización. Aquí se calcula para todos los servicios de la tabla.
der <- merge(x[te == 1, .N, by = .(servicio_salud_res, cod = cod_hospital_trombectomia)],
             HOSP[, .(cod, hospital, hospital_corto, ss_ubicacion)], by = "cod")
der[, pct := 100 * N / sum(N), by = servicio_salud_res]
der[, otro_servicio := ss_ubicacion != servicio_salud_res]
setorder(der, servicio_salud_res, -N)
fwrite(der, file.path(out, "tabla3_hospital_de_realizacion_todos.csv"), bom = TRUE)

FILAS <- c("METROPOLITANO CENTRAL", "METROPOLITANO SURORIENTE",                    # mayor proporción
           "ARAUCO", "METROPOLITANO NORTE", "METROPOLITANO OCCIDENTE", "ÑUBLE",      # sin centro
           "VALPARAISO SAN ANTONIO", "DEL RELONCAVÍ")                                # con centro, bajo lo esperado
top2 <- ss_tab[order(-pct)][1:2, servicio_salud_res]
stopifnot(identical(top2, FILAS[1:2]))
GRUPO <- c(rep("a", 2), rep("b", 4), rep("c", 2))
t3 <- rbindlist(lapply(seq_along(FILAS), function(i) {
  s <- FILAS[i]; r <- ss_tab[servicio_salud_res == s]; dd <- der[servicio_salud_res == s]
  hp <- dd[1]
  stopifnot(nrow(dd[N == hp$N]) == 1)    # hospital principal sin empate
  data.table(
    servicio_salud_res = s, grupo = GRUPO[i],
    `Servicio de salud de residencia` = paste0(nombre_ss[[s]], "ᵃ"),
    `Centro propio (lista 2020)` = ifelse(r$centro_te == 1, "Sí", "No"),
    Episodios = ent(r$episodios), `Trombectomías` = ent(r$trombectomias),
    `% (IC 95%)` = fmt_ci(r$pct, r$li, r$ls, 2),
    `Tratadas en un hospital de otro servicio, n (%)` = paste0(ent(sum(dd[otro_servicio == TRUE, N])), " (",
                                                                num(100 * sum(dd[otro_servicio == TRUE, N]) / r$trombectomias, 1), ")"),
    `Hospital principal, n (%)` = paste0(hp$hospital_corto,
                                         ifelse(hp$otro_servicio, paste0(" [", nombre_ss[[hp$ss_ubicacion]], "]"), ""),
                                         ", ", ent(hp$N), " (", num(hp$pct, 1), ")"),
    # columnas de control (no van al Word)
    episodios_n = r$episodios, te_n = r$trombectomias, otro_n = sum(dd[otro_servicio == TRUE, N]),
    hosp_principal = hp$hospital, hosp_principal_n = hp$N, ef_A1b = r$ef_A1b, ef_li = r$ef_li, ef_ls = r$ef_ls)
}))
t3[, `Servicio de salud de residencia` := paste0(nombre_ss[servicio_salud_res], c("ᵃ", "ᵇ", "ᶜ")[match(grupo, c("a", "b", "c"))])]

# --- Coherencia con S9 y S10 (cifras publicadas en la fase 5 y en la Figura 2 de la fase 2)
v2 <- fread(file.path(dir_f2, "figura2_trombectomia_por_servicio.csv"), encoding = "UTF-8")
chk <- merge(t3[, .(servicio_salud_res, te_n, episodios_n)], v2[, .(servicio_salud_res, eventos, n)], by = "servicio_salud_res")
stopifnot(nrow(chk) == 8, all(chk$te_n == chk$eventos), all(chk$episodios_n == chk$n))
s10 <- data.table(   # S10 (A1_derivacion_servicios_sin_centro.csv), citado en fase5_resultados_e_interpretacion.md
  servicio_salud_res = c("ARAUCO", "METROPOLITANO NORTE", "METROPOLITANO OCCIDENTE", "ÑUBLE"),
  hospital = c("Hospital Clínico Regional Dr. Guillermo Grant Benavente", "Instituto de Neurocirugía Dr. Alfonso Asenjo",
               "Instituto de Neurocirugía Dr. Alfonso Asenjo", "Hospital Clínico Herminda Martín"),
  N_s10 = c(26L, 27L, 47L, 24L), total_s10 = c(26L, 54L, 95L, 31L))
c10 <- merge(s10, t3[, .(servicio_salud_res, hosp_principal, hosp_principal_n, te_n)], by = "servicio_salud_res")
stopifnot(all(c10$hospital == c10$hosp_principal), all(c10$N_s10 == c10$hosp_principal_n), all(c10$total_s10 == c10$te_n))
s9 <- data.table(    # S9 (Tabla A1-S), efecto del servicio en A1b publicado en la fase 5 (2 decimales en texto: 1)
  servicio_salud_res = FILAS, ef_s9 = c(2.29, 1.98, 29.0, 10.5, 9.3, 4.2, 0.32, 0.46),
  dec = c(2, 2, 1, 1, 1, 1, 2, 2))
c9 <- merge(s9, t3[, .(servicio_salud_res, ef_A1b)], by = "servicio_salud_res")
c9[, coincide := round(ef_A1b, dec) == ef_s9]
print(c9); stopifnot(all(c9$coincide))
fwrite(c9, file.path(out, "tabla3_control_S9_efecto_servicio.csv"), bom = TRUE)

# --- Salidas
cols_pub <- c("Servicio de salud de residencia", "Centro propio (lista 2020)", "Episodios", "Trombectomías",
              "% (IC 95%)", "Tratadas en un hospital de otro servicio, n (%)", "Hospital principal, n (%)")
t3_pub <- t3[, ..cols_pub]
t3_csv <- copy(t3_pub)[, `Servicio de salud de residencia` := nombre_ss[t3$servicio_salud_res]][, Grupo := t3$grupo]
fwrite(t3_csv, file.path(out, "Tabla3_servicios_atipicos.csv"), bom = TRUE)
fwrite(t3, file.path(out, "tabla3_con_controles.csv"), bom = TRUE)

pie <- c(
  "Red pública GRD, 2019–2025. Servicio de salud según residencia. % de episodios con trombectomía (39.74), con IC 95% de Wilson; las cifras coinciden con las Tablas S9 y S10.",
  "Centro propio: el servicio tiene un hospital público que ofrecía trombectomía en septiembre de 2020 según la lista oficial del Ministerio de Salud.",
  "Hospital de otro servicio: hospital donde se registró el 39.74 ubicado en un servicio de salud distinto del de residencia. Entre corchetes, servicio donde se ubica el hospital principal cuando no es el de residencia.",
  "ᵃ Los dos servicios con mayor proporción de trombectomía. ᵇ Sin centro propio y con más trombectomía que la esperada en el modelo multinivel con centro propio (Tabla S9). ᶜ Con centro propio y con menos trombectomía que la esperada (Tabla S9).",
  "IC: intervalo de confianza. HUAP: Hospital de Urgencia Asistencia Pública.")
ft <- flextable(t3_pub)
ft <- font(ft, fontname = "Arial", part = "all"); ft <- fontsize(ft, size = 8, part = "all")
ft <- bold(ft, part = "header"); ft <- align(ft, j = 2:6, align = "center", part = "all")
ft <- align(ft, j = c(1, 7), align = "left", part = "all")
ft <- border_remove(ft)
ft <- hline_top(ft, border = fp_border(width = 1), part = "header")
ft <- hline_bottom(ft, border = fp_border(width = 0.75), part = "header")
ft <- hline_bottom(ft, border = fp_border(width = 1), part = "body")
ft <- padding(ft, padding.top = 1.5, padding.bottom = 1.5, padding.left = 2, padding.right = 2, part = "all")
ft <- width(ft, j = 1:7, width = c(1.45, 0.65, 0.65, 0.75, 1.05, 1.0, 1.85))
ft <- add_footer_lines(ft, values = pie)
ft <- fontsize(ft, size = 7, part = "footer"); ft <- font(ft, fontname = "Arial", part = "footer")
ft <- set_caption(ft, caption = as_paragraph(as_chunk(
  "Tabla 3. Servicios de salud atípicos: trombectomía y hospital de realización, 2019–2025.",
  props = fp_text(font.family = "Arial", font.size = 9, bold = TRUE))))
doc <- read_docx()
doc <- body_add_flextable(doc, ft)
doc <- body_end_section_landscape(doc)
print(doc, target = file.path(out, "Tabla3_servicios_atipicos.docx"))
cat("Caracteres del título:", nchar("Servicios de salud atípicos: trombectomía y hospital de realización, 2019–2025."), "\n")

# =============================================================================
# Punto 4. Cifras de apoyo (descriptivas)
# =============================================================================
# 4a. % de episodios con trombectomía que tienen 99.10 en el episodio, por año: nacional y
#     los 5 hospitales con más trombectomías (hospital donde se registró el 39.74)
te_ep <- x[te == 1]
stopifnot(sum(te_ep$trombolisis) == 558)
a_nac <- te_ep[, .(con_9910 = sum(trombolisis), n = .N), by = anio][order(anio)]
a_nac <- rbind(a_nac, te_ep[, .(anio = 9999L, con_9910 = sum(trombolisis), n = .N)])
a_nac[, ambito := "Nacional"]
top5 <- te_ep[, .N, by = cod_hospital_trombectomia][order(-N)][1:5, cod_hospital_trombectomia]
a_h <- te_ep[cod_hospital_trombectomia %in% top5, .(con_9910 = sum(trombolisis), n = .N),
             by = .(cod = cod_hospital_trombectomia, anio)]
a_h <- rbind(a_h, te_ep[cod_hospital_trombectomia %in% top5, .(anio = 9999L, con_9910 = sum(trombolisis), n = .N),
                        by = .(cod = cod_hospital_trombectomia)])
a_h <- merge(a_h, HOSP[, .(cod, ambito = hospital_corto)], by = "cod")[, cod := NULL]
a4 <- rbind(a_nac, a_h, use.names = TRUE)
w <- wilson(a4$con_9910, a4$n); a4[, `:=`(pct = 100 * w$p, li = 100 * w$lo, ls = 100 * w$hi)]
a4[, ambito := factor(ambito, levels = c("Nacional", HOSP[match(top5, cod), hospital_corto]))]
setorder(a4, ambito, anio)                       # 9999 (total) queda al final de cada ámbito
a4[, anio := ifelse(anio == 9999L, "2019–2025", as.character(anio))]
fwrite(a4, file.path(out, "cifras_4a_trombectomias_con_9910.csv"), bom = TRUE)
# Tabla ancha (n/N; %) para lectura
a4w <- dcast(a4[, .(ambito, anio, c = paste0(con_9910, "/", n, " (", num(pct, 1), ")"))], ambito ~ anio, value.var = "c")
setcolorder(a4w, c("ambito", as.character(2019:2025), "2019–2025"))
fwrite(a4w, file.path(out, "cifras_4a_trombectomias_con_9910_ancha.csv"), bom = TRUE)

# 4b. Proporción sin ajustar por grupo de edad y por Charlson
grad <- function(var, etiqueta) {
  g <- x[, .(n = .N, tl = sum(tl), te = sum(te), any = sum(rep_any)), by = .(nivel = get(var))][order(nivel)]
  for (v in c("tl", "te", "any")) {
    w <- wilson(g[[v]], g$n)
    g[, paste0(v, c("_pct", "_li", "_ls")) := list(100 * w$p, 100 * w$lo, 100 * w$hi)]
  }
  g[, variable := etiqueta][]
}
b4 <- rbind(grad("grupo_edad", "Grupo de edad"), grad("charlson_cat", "Charlson"))
b4[, nivel := gsub(">=", "≥", gsub("-", "–", as.character(nivel)))]
fwrite(b4, file.path(out, "cifras_4b_gradiente_edad_charlson.csv"), bom = TRUE)

# 4c. Proporciones nacionales 2019, 2020 y 2021
c4 <- x[anio %in% 2019:2021, .(n = .N, tl = sum(tl), te = sum(te), any = sum(rep_any)), by = anio][order(anio)]
for (v in c("tl", "te", "any")) {
  w <- wilson(c4[[v]], c4$n)
  c4[, paste0(v, c("_pct", "_li", "_ls")) := list(100 * w$p, 100 * w$lo, 100 * w$hi)]
}
fwrite(c4, file.path(out, "cifras_4c_nacional_2019_2021.csv"), bom = TRUE)

# =============================================================================
# Punto 1. Tabla conjunta de las cuatro OR medianas (desde rev_mor.R)
# =============================================================================
if (!is.na(dir_mor) && file.exists(file.path(dir_mor, "mor_cuatro_modelos.csv"))) {
  m4 <- fread(file.path(dir_mor, "mor_cuatro_modelos.csv"), encoding = "UTF-8")
  stopifnot(all(m4$coincide_publicado), all(m4$metodo == "AGHQ 10 puntos"), all(m4$conv == "" | is.na(m4$conv)))
  tm <- data.table(
    Desenlace = c("Cualquier reperfusión", "Cualquier reperfusión", "Trombectomía", "Trombectomía"),
    `Covariable de nivel servicio` = c("Ninguna", "Macrozona", "Ninguna", "Centro propio (lista 2020)"),
    `Varianza entre servicios, σ² (IC 95%)` = paste0(num(m4$sigma2, 3), " (", num(m4$sigma2_li, 3), "–", num(m4$sigma2_ls, 3), ")"),
    `OR mediana (IC 95%)` = paste0(num(m4$mor, 2), " (", num(m4$mor_li, 2), "–", num(m4$mor_ls, 2), ")"),
    `Varianza explicada` = ifelse(is.na(m4$pcv), "–", paste0(num(100 * m4$pcv, 0), "%")))
  fwrite(tm, file.path(out, "Tabla_OR_mediana_cuatro_modelos.csv"), bom = TRUE)
  ftm <- flextable(tm)
  ftm <- font(ftm, fontname = "Arial", part = "all"); ftm <- fontsize(ftm, size = 8, part = "all")
  ftm <- bold(ftm, part = "header"); ftm <- align(ftm, j = 3:5, align = "center", part = "all")
  ftm <- merge_v(ftm, j = 1); ftm <- valign(ftm, j = 1, valign = "top")
  ftm <- border_remove(ftm)
  ftm <- hline_top(ftm, border = fp_border(width = 1), part = "header")
  ftm <- hline_bottom(ftm, border = fp_border(width = 0.75), part = "header")
  ftm <- hline_bottom(ftm, border = fp_border(width = 1), part = "body")
  ftm <- width(ftm, j = 1:5, width = c(1.3, 1.6, 1.7, 1.3, 0.9))
  ftm <- add_footer_lines(ftm, c(
    "Regresión logística multinivel con intercepto aleatorio por servicio de salud de residencia (29 servicios; 86.091 episodios), ajustada por grupo de edad, sexo, año y Charlson. Cuadratura de Gauss-Hermite adaptativa de 10 puntos.",
    "IC 95% de σ² por perfil de verosimilitud; OR mediana = exp(0,6745·√(2σ²)), aplicada a σ² y a sus dos límites. Varianza explicada = 1 − σ²(con covariable)/σ²(sin covariable).",
    "Centro propio: el servicio tiene un hospital público que ofrecía trombectomía en septiembre de 2020 según la lista oficial del Ministerio de Salud."))
  ftm <- fontsize(ftm, size = 7, part = "footer"); ftm <- font(ftm, fontname = "Arial", part = "footer")
  ftm <- set_caption(ftm, caption = as_paragraph(as_chunk(
    "Tabla S. Variación entre servicios de salud: OR mediana de cualquier reperfusión y de trombectomía, con y sin covariable de nivel servicio.",
    props = fp_text(font.family = "Arial", font.size = 9, bold = TRUE))))
  dm <- read_docx(); dm <- body_add_flextable(dm, ftm)
  print(dm, target = file.path(out, "Tabla_OR_mediana_cuatro_modelos.docx"))
}

# =============================================================================
# Texto con las cifras listas para citar (puntos 1 y 4)
# =============================================================================
L <- character()
add <- function(...) L <<- c(L, paste0(...))
ic <- function(p, l, u, k = 1) paste0(num(p, k), "% (IC 95% ", num(l, k), " a ", num(u, k), ")")
add("CIFRAS PARA RESULTADOS — revisión por pares (RChNP). Generado por rev_tabla3_cifras.R el ", format(Sys.Date(), "%d-%m-%Y"), ".")
add("Todas las cifras salen de código ejecutado sobre base_analitica_acv_2019_2025.csv (86.091 episodios).")
add("")
add("1) OR MEDIANA (MOR) ENTRE SERVICIOS DE SALUD, CON IC 95% DE PERFIL DE VEROSIMILITUD")
if (!is.na(dir_mor) && file.exists(file.path(dir_mor, "mor_cuatro_modelos.csv"))) {
  m <- fread(file.path(dir_mor, "mor_cuatro_modelos.csv"), encoding = "UTF-8")
  for (i in seq_len(nrow(m))) add("- ", m$modelo[i], ": OR mediana ", num(m$mor[i], 2), " (IC 95% ",
                                  num(m$mor_li[i], 2), " a ", num(m$mor_ls[i], 2), "); varianza entre servicios ",
                                  num(m$sigma2[i], 3), " (", num(m$sigma2_li[i], 3), " a ", num(m$sigma2_ls[i], 3), ").")
  add("- Fracción de la varianza entre servicios explicada: macrozona ", num(100 * m$pcv[2], 0),
      "% (cualquier reperfusión); centro propio ", num(100 * m$pcv[4], 0), "% (trombectomía).")
  add("- Frase sugerida: «La OR mediana entre servicios de salud fue ", num(m$mor[1], 2), " (IC 95% ", num(m$mor_li[1], 2),
      " a ", num(m$mor_ls[1], 2), ") sin macrozona y ", num(m$mor[2], 2), " (", num(m$mor_li[2], 2), " a ",
      num(m$mor_ls[2], 2), ") con macrozona para cualquier reperfusión, y ", num(m$mor[3], 2), " (", num(m$mor_li[3], 2),
      " a ", num(m$mor_ls[3], 2), ") sin covariable de servicio y ", num(m$mor[4], 2), " (", num(m$mor_li[4], 2), " a ",
      num(m$mor_ls[4], 2), ") con centro propio para la trombectomía.»")
} else add("- (pendiente: ejecutar rev_mor.R)")
add("")
add("4a) TROMBECTOMÍAS CON 99.10 REGISTRADO EN EL EPISODIO (piso de la trombólisis previa)")
for (h in levels(a4$ambito)) {
  r <- a4[ambito == h]
  add("- ", h, ": ", paste0(r$anio, " ", r$con_9910, "/", r$n, " (", num(r$pct, 1), "%)", collapse = "; "), ".")
}
rn <- a4[ambito == "Nacional" & anio == "2019–2025"]
add("- Frase sugerida: «El ", num(rn$pct, 1), "% (", ent(rn$con_9910), "/", ent(rn$n), "; IC 95% ", num(rn$li, 1), " a ",
    num(rn$ls, 1), ") de los episodios con trombectomía tuvo 99.10 registrado, sin aumento sostenido entre 2019 (",
    num(a4[ambito == "Nacional" & anio == "2019", pct], 1), "%) y 2025 (", num(a4[ambito == "Nacional" & anio == "2025", pct], 1),
    "%).» [revisar la redacción con la serie completa de arriba]")
add("")
add("4b) PROPORCIÓN SIN AJUSTAR POR GRUPO DE EDAD Y POR CHARLSON")
for (v in unique(b4$variable)) {
  r <- b4[variable == v]
  add("- ", v, ", solo trombólisis: ", paste0(r$nivel, " ", ic(r$tl_pct, r$tl_li, r$tl_ls), collapse = "; "), ".")
  add("- ", v, ", trombectomía: ", paste0(r$nivel, " ", ic(r$te_pct, r$te_li, r$te_ls, 2), collapse = "; "), ".")
  add("- ", v, ", cualquier reperfusión: ", paste0(r$nivel, " ", ic(r$any_pct, r$any_li, r$any_ls), collapse = "; "), ".")
}
mono <- function(v) all(diff(v) < 0)
add("- Descenso monótono entre categorías consecutivas (sin ajustar): edad — solo trombólisis ",
    ifelse(mono(b4[variable == "Grupo de edad", tl_pct]), "sí", "no"), ", trombectomía ",
    ifelse(mono(b4[variable == "Grupo de edad", te_pct]), "sí", "no"), ", cualquier reperfusión ",
    ifelse(mono(b4[variable == "Grupo de edad", any_pct]), "sí", "no"), "; Charlson — solo trombólisis ",
    ifelse(mono(b4[variable == "Charlson", tl_pct]), "sí", "no"), ", trombectomía ",
    ifelse(mono(b4[variable == "Charlson", te_pct]), "sí", "no"), ", cualquier reperfusión ",
    ifelse(mono(b4[variable == "Charlson", any_pct]), "sí", "no"), ".")
add("")
add("4c) PROPORCIONES NACIONALES 2019–2021")
for (i in seq_len(nrow(c4))) add("- ", c4$anio[i], " (", ent(c4$n[i]), " episodios): solo trombólisis ",
  ic(c4$tl_pct[i], c4$tl_li[i], c4$tl_ls[i]), "; trombectomía ", ic(c4$te_pct[i], c4$te_li[i], c4$te_ls[i], 2),
  "; cualquier reperfusión ", ic(c4$any_pct[i], c4$any_li[i], c4$any_ls[i]), ".")
add("")
add("4d) EGRESOS ADULTOS CON DIAGNÓSTICO PRINCIPAL I64, I65 O I66 (unidad: egreso; traslados sin fusionar)")
if (!is.na(f_4d) && file.exists(f_4d)) {
  q <- fread(f_4d, encoding = "UTF-8")
  setnames(q, gsub("\\.", "", names(q)))      # con_99.10 -> con_9910
  ref <- q[diagnostico == "I63 sin I63.6 (referencia)" & anio == "2019–2025"]
  stopifnot(ref$egresos_todas_edades == 86897, ref$egresos_adultos == 86765)   # control con el diagrama de flujo
  add("- Control: I63 sin I63.6 = 86.897 egresos (todas las edades) y 86.765 adultos, iguales al diagrama de flujo.")
  for (g in c("I64", "I65", "I66", "I64 + I65 + I66", "I63 sin I63.6 (referencia)")) {
    r <- q[diagnostico == g & anio == "2019–2025"]
    add("- ", g, ", 2019–2025: ", ent(r$egresos_adultos), " egresos; con 99.10 ", ent(r$con_9910), ", con 39.74 ",
        ent(r$con_3974), "; con alguno ", ent(r$con_9910_o_3974), " (", num(100 * r$con_9910_o_3974 / r$egresos_adultos, 1), "%).")
  }
  y <- q[diagnostico == "I64 + I65 + I66" & anio != "2019–2025"]
  add("- I64 + I65 + I66 por año (egresos / con 99.10 o 39.74): ",
      paste0(y$anio, " ", ent(y$egresos_adultos), "/", ent(y$con_9910_o_3974), collapse = "; "), ".")
  o <- q[diagnostico == "I64 + I65 + I66" & anio == "2019–2025"]
  tot_eg <- ref$egresos_adultos + o$egresos_adultos; tot_ev <- ref$con_9910_o_3974 + o$con_9910_o_3974
  add("- Los egresos I64–I66 equivalen al ", num(100 * o$egresos_adultos / ref$egresos_adultos, 1),
      "% de los egresos I63. Del total de egresos I63–I66 con 99.10 o 39.74, el ", num(100 * o$con_9910_o_3974 / tot_ev, 1),
      "% (", ent(o$con_9910_o_3974), "/", ent(tot_ev), ") tiene diagnóstico principal fuera de I63: 99.10 ",
      num(100 * o$con_9910 / (o$con_9910 + ref$con_9910), 1), "%; 39.74 ", num(100 * o$con_3974 / (o$con_3974 + ref$con_3974), 1), "%.")
  add("- Escenario descriptivo: si se sumaran I64–I66, la proporción de egresos adultos con 99.10 o 39.74 pasaría de ",
      num(100 * ref$con_9910_o_3974 / ref$egresos_adultos, 2), "% (solo I63) a ", num(100 * tot_ev / tot_eg, 2), "% (I63–I66).")
  add("- Fuente: corrida de rev_4d_I64_I65_I66.py sobre las bases GRD públicas completas (chat de la fase 1, 09-12-2026).")
} else {
  add("- No calculable con la base analítica: solo contiene episodios con diagnóstico principal I63.")
  add("  Requiere las bases GRD anuales originales. Script: rev_4d_I64_I65_I66.py.")
}
writeLines(L, file.path(out, "Cifras_para_Resultados_puntos_1_y_4.txt"), useBytes = FALSE)
cat(L, sep = "\n")
