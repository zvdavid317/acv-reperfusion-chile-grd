# =============================================================================
# Revisión RChNP — Punto 2: Figuras 1 y 2 (mismos datos y estilo; cambios pedidos por la revisión)
# Uso: LANG=C.UTF-8 Rscript rev_figuras.R <base_analitica.csv> <dir_scripts> <dir_salida> \
#        [<dir_fase2_resultados>] [<dir_version_anterior>] [<Tabla3_servicios_atipicos.csv>]
#   <dir_fase2_resultados>: carpeta 'resultados' de la fase 2 (proporciones_principal.csv y
#   figura2_trombectomia_por_servicio.csv) para comprobar que las cifras graficadas no cambian.
#   <dir_version_anterior>: figura1_datos.csv y figura2_datos.csv de la versión entregada antes
#   (controles/ de rchnp_revision_pares_entrega.zip).
#   <Tabla3_servicios_atipicos.csv>: para verificar que los servicios con † son los atípicos de la Tabla 3.
# Segunda revisión (2026-12-10), solo presentación: Figura 2 con † y banda gris también en Ñuble
#   (6 atípicos = grupos b y c de la Tabla 3) y sin leyenda escrita dentro de la imagen;
#   Figura 1 con rótulos de n a 7 pt.
# Cambios respecto de la versión vigente (fase 2 / fase 5):
#   Figura 1: n de episodios por año y macrozona bajo el eje; leyenda con las cinco macrozonas,
#     cada una con forma y tipo de línea propios; Sur con triángulo invertido relleno (antes rombo
#     pequeño); nota en Norte y Austral (trombectomía) por <10 eventos sin tendencia estimada.
#   Figura 2: † y banda gris en los cinco servicios atípicos; ◆ y negrita para servicios con
#     centro (lista MINSAL 2020) como en la fase 5; Sur ya no usa rombo (no se confunde con ◆).
#   Tamaño: Figura 1 15 × 10,5 cm; Figura 2 10 × 15 cm. TIFF 600 dpi LZW, PDF y PNG 300 dpi.
# =============================================================================
args <- commandArgs(trailingOnly = TRUE)
f_in <- args[1]; dir_s <- args[2]; out <- args[3]; dir_f2 <- if (length(args) >= 4) args[4] else NA
dir_prev <- if (length(args) >= 5) args[5] else NA
f_t3 <- if (length(args) >= 6) args[6] else NA
dir.create(out, recursive = TRUE, showWarnings = FALSE)
source(file.path(dir_s, "rev_comun.R"))
suppressPackageStartupMessages(library(ragg))
FAM <- "Liberation Sans"   # sans con métricas de Arial; misma fuente en TIFF, PNG y PDF
update_geom_defaults("text", list(family = FAM))

OUTC <- c(tl = "Solo trombólisis", te = "Trombectomía")
# Proporciones anuales: misma función que fase2_analisis.R
proporciones <- function(xx) {
  res <- list()
  for (o in names(OUTC)) {
    a <- xx[, .(eventos = sum(get(o)), n = .N), by = .(macrozona = as.character(macrozona), anio)]
    b <- xx[, .(eventos = sum(get(o)), n = .N), by = .(anio)][, macrozona := "Nacional"]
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
pr <- proporciones(x)
fwrite(pr, file.path(out, "figura1_datos.csv"))

# Estilo (paleta validada de las fases 2 y 5; formas y líneas como codificación sin color)
PAL  <- c(Norte = "#2a78d6", Centro = "#eb6834", Metropolitana = "#1baf7a", Sur = "#eda100",
          Austral = "#e87ba4", Nacional = "grey55")
SHP  <- c(Norte = 16, Centro = 17, Metropolitana = 15, Sur = 25, Austral = 21, Nacional = NA)
FILL <- c(Norte = "#2a78d6", Centro = "#eb6834", Metropolitana = "#1baf7a", Sur = "#eda100",
          Austral = "white", Nacional = NA)
LTY  <- c(Norte = "solid", Centro = "52", Metropolitana = "12", Sur = "1252", Austral = "solid",
          Nacional = "22")
PSZ  <- c(Norte = 1.35, Centro = 1.35, Metropolitana = 1.35, Sur = 1.05, Austral = 1.3, Nacional = 1)
coma <- label_number(decimal.mark = ",", big.mark = ".", accuracy = 1)
tema <- theme_classic(base_size = 7, base_family = FAM) +
  theme(strip.background = element_blank(), strip.text = element_text(face = "bold", size = 7),
        axis.line = element_line(linewidth = 0.3, colour = "grey30"),
        axis.ticks = element_line(linewidth = 0.3, colour = "grey30"),
        axis.text = element_text(colour = "grey15", size = 6),
        panel.grid.major.y = element_line(linewidth = 0.2, colour = "grey88"),
        legend.position = "bottom", legend.title = element_blank(),
        legend.text = element_text(size = 6.5), legend.key.width = unit(7, "mm"),
        legend.margin = margin(0, 0, 0, 0), plot.margin = margin(4, 6, 4, 4))
guardar <- function(p, nombre, w_cm, h_cm) {
  f <- file.path(out, nombre)
  ggsave(paste0(f, ".tiff"), p, width = w_cm, height = h_cm, units = "cm", dpi = 600,
         device = ragg::agg_tiff, compression = "lzw", bg = "white")
  ggsave(paste0(f, ".pdf"), p, width = w_cm, height = h_cm, units = "cm", device = cairo_pdf, bg = "white")
  ggsave(paste0(f, ".png"), p, width = w_cm, height = h_cm, units = "cm", dpi = 300,
         device = ragg::agg_png, bg = "white")
}

# ----------------------------------------------------------------------------
# Figura 1
# ----------------------------------------------------------------------------
f1 <- pr[macrozona != "Nacional"][, serie := factor(as.character(macrozona), levels = names(PAL))]
f1[, macrozona := factor(as.character(macrozona), levels = MACRO)]
nac <- pr[macrozona == "Nacional", .(desenlace, anio, pct)]
nac <- nac[, .(macrozona = factor(MACRO, levels = MACRO)), by = .(desenlace, anio, pct)]
nac[, serie := factor("Nacional", levels = names(PAL))]
f1[, desenlace := factor(desenlace, levels = OUTC)]; nac[, desenlace := factor(desenlace, levels = OUTC)]

# Macrozonas con <10 trombectomías en el período (sin tendencia estimada)
ev_te <- x[, .(ev = sum(te)), by = macrozona][ev < 10]
nota <- ev_te[, .(macrozona = factor(as.character(macrozona), levels = MACRO),
                  desenlace = factor(OUTC[["te"]], levels = OUTC),
                  lab = paste0(ev, ifelse(ev == 1, " evento", " eventos"), " en 2019–2025\n(tendencia no estimada)"))]
# n de episodios por año y macrozona, bajo el eje de la fila inferior (trombectomía)
ymax_te <- max(f1[desenlace == OUTC[["te"]], ls])
nrow_lab <- x[, .N, by = .(macrozona, anio)][, `:=`(
  macrozona = factor(as.character(macrozona), levels = MACRO),
  desenlace = factor(OUTC[["te"]], levels = OUTC), lab = ent(N))]
Y_N <- -0.235 * ymax_te          # posición del n (debajo de las etiquetas del eje)
PT_N <- 7                         # tamaño de los rótulos de n en puntos (segunda revisión)
MARGEN_N <- 46                    # espacio (pt) entre el eje y su título para los rótulos de n
ALTO_F1 <- 10.5                   # cm
etq_n <- data.table(macrozona = factor("Norte", levels = MACRO), desenlace = factor(OUTC[["te"]], levels = OUTC))

p1 <- ggplot(f1, aes(anio, pct)) +
  geom_line(data = nac, aes(colour = serie, linetype = serie, group = 1), linewidth = 0.45) +
  geom_errorbar(aes(ymin = li, ymax = ls, colour = serie), width = 0, linewidth = 0.3, alpha = 0.65,
                show.legend = FALSE) +
  geom_line(aes(colour = serie, linetype = serie), linewidth = 0.45) +
  geom_point(aes(colour = serie, shape = serie, fill = serie, size = serie), stroke = 0.55) +
  geom_text(data = nota, aes(x = 2022, y = ymax_te * 0.97, label = lab), inherit.aes = FALSE,
            size = 1.85, lineheight = 0.95, colour = "grey25", vjust = 1) +
  geom_text(data = nrow_lab, aes(x = anio, y = Y_N, label = lab), inherit.aes = FALSE,
            angle = 90, hjust = 1, size = PT_N / .pt, colour = "grey20") +
  geom_text(data = etq_n, aes(x = 2018.25, y = Y_N, label = "n"), inherit.aes = FALSE,
            hjust = 1, vjust = 0.5, size = PT_N / .pt, fontface = "italic", colour = "grey20") +
  facet_grid(desenlace ~ macrozona, scales = "free_y", switch = "y") +
  scale_colour_manual(values = PAL, breaks = names(PAL), drop = FALSE) +
  scale_shape_manual(values = SHP, breaks = names(PAL), drop = FALSE) +
  scale_fill_manual(values = FILL, breaks = names(PAL), drop = FALSE) +
  scale_linetype_manual(values = LTY, breaks = names(PAL), drop = FALSE) +
  scale_size_manual(values = PSZ, breaks = names(PAL), drop = FALSE) +
  scale_x_continuous(breaks = c(2019, 2022, 2025), expand = expansion(add = 0.45)) +
  scale_y_continuous(labels = coma, expand = expansion(mult = c(0, 0.05)), limits = c(0, NA), oob = scales::oob_keep) +
  coord_cartesian(clip = "off") +
  labs(x = "Año de egreso", y = "Episodios (%)") +
  tema + theme(strip.placement = "outside", panel.spacing.x = unit(3.2, "mm"),
               panel.spacing.y = unit(3, "mm"),
               axis.title.x = element_text(margin = margin(t = MARGEN_N)))
guardar(p1, "Figura1_proporcion_anual_macrozona", 15, ALTO_F1)

# ----------------------------------------------------------------------------
# Figura 2
# ----------------------------------------------------------------------------
f2 <- x[, .(eventos = sum(te), n = .N, centro = centro_te[1]), by = .(servicio_salud_res, macrozona)]
w <- wilson(f2$eventos, f2$n); f2[, `:=`(pct = 100 * w$p, li = 100 * w$lo, ls = 100 * w$hi)]
# Atípicos de la Tabla 3 (grupos b y c). Ñuble se agrega en la segunda revisión.
ATIPICOS_F2 <- c("ARAUCO", "METROPOLITANO NORTE", "METROPOLITANO OCCIDENTE", "ÑUBLE",
                 "DEL RELONCAVÍ", "VALPARAISO SAN ANTONIO")
if (!is.na(f_t3)) {
  t3 <- fread(f_t3, encoding = "UTF-8")
  t3_atip <- t3[Grupo %in% c("b", "c"), `Servicio de salud de residencia`]
  stopifnot(setequal(t3_atip, nombre_ss[ATIPICOS_F2]))
}
f2[, atipico := servicio_salud_res %in% ATIPICOS_F2]
f2[, ss_lab := paste0(nombre_ss[servicio_salud_res], ifelse(centro == 1, " ◆", ""),
                      ifelse(atipico, " †", ""))]
setorder(f2, pct, n); f2[, ss_lab := factor(ss_lab, levels = ss_lab)]
f2[, etiqueta := paste0(ent(eventos), "/", ent(n))]
f2[, serie := factor(as.character(macrozona), levels = MACRO)]
stopifnot(sum(f2$eventos) == 1524, sum(f2$n) == 86091, sum(f2$centro) == 8, sum(f2$atipico) == 6)
fwrite(f2, file.path(out, "figura2_datos.csv"))
nac_te <- 100 * mean(x$te); xmax <- max(f2$ls) * 1.02

PAL5 <- PAL[MACRO]; SHP5 <- SHP[MACRO]; FILL5 <- FILL[MACRO]
p2 <- ggplot(f2, aes(pct, ss_lab)) +
  geom_tile(data = f2[atipico == TRUE], aes(x = (xmax + 1.6) / 2, y = ss_lab),
            width = xmax + 1.6, height = 0.9, inherit.aes = FALSE, fill = "grey92") +
  geom_vline(xintercept = nac_te, linetype = "22", colour = "grey45", linewidth = 0.35) +
  geom_errorbarh(aes(xmin = li, xmax = ls, colour = serie), height = 0, linewidth = 0.4) +
  geom_point(aes(colour = serie, shape = serie, fill = serie, size = serie), stroke = 0.6) +
  geom_text(aes(x = xmax + 0.25, label = etiqueta), hjust = 0, size = 1.85, colour = "grey30") +
  annotate("text", x = nac_te + 0.08, y = 1.1, label = paste0("Nacional ", num(nac_te, 1), "%"),
           hjust = 0, size = 1.9, colour = "grey30") +
  annotate("text", x = xmax + 0.25, y = nrow(f2) + 1, label = "n/N", hjust = 0, size = 1.9,
           fontface = "bold", colour = "grey30") +
  scale_colour_manual(values = PAL5, breaks = MACRO, name = "Macrozona") +
  scale_shape_manual(values = SHP5, breaks = MACRO, name = "Macrozona") +
  scale_fill_manual(values = FILL5, breaks = MACRO, name = "Macrozona") +
  scale_size_manual(values = PSZ[MACRO] * 1.15, breaks = MACRO, name = "Macrozona") +
  scale_x_continuous(labels = coma, breaks = seq(0, floor(xmax), 1), expand = expansion(mult = c(0.01, 0))) +
  scale_y_discrete(limits = levels(f2$ss_lab)) +
  coord_cartesian(xlim = c(0, xmax + 1.6), ylim = c(0.5, nrow(f2) + 1.3), clip = "off") +
  labs(x = "Episodios con trombectomía, 2019–2025 (%)", y = NULL) +
  guides(colour = guide_legend(nrow = 2, title.position = "top", title.hjust = 0.5)) +
  tema + theme(panel.grid.major.y = element_blank(),
               panel.grid.major.x = element_line(linewidth = 0.2, colour = "grey88"),
               axis.text.y = suppressWarnings(element_text(size = 5.8, colour = "grey10",
                                face = ifelse(f2$centro == 1, "bold", "plain"))),
               legend.title = element_text(size = 6.5), legend.text = element_text(size = 6.5))
suppressWarnings(guardar(p2, "Figura2_trombectomia_servicio_salud", 10, 15))
# Control del orden dibujado (de abajo hacia arriba) y de la negrita
orden_dibujado <- suppressWarnings(ggplot_build(p2)$layout$panel_params[[1]]$y$get_labels())
stopifnot(identical(as.character(orden_dibujado), levels(f2$ss_lab)))
stopifnot(identical(grepl("\u25C6", orden_dibujado), f2$centro == 1))

# ----------------------------------------------------------------------------
# Control: las cifras graficadas no cambian respecto de la versión vigente
# ----------------------------------------------------------------------------
ctrl <- list()
if (!is.na(dir_f2)) {
  v1 <- fread(file.path(dir_f2, "proporciones_principal.csv"), encoding = "UTF-8")
  a <- merge(pr[, .(desenlace, macrozona = as.character(macrozona), anio, eventos, n, pct, li, ls)],
             v1[, .(desenlace, macrozona, anio, eventos_v = eventos, n_v = n, pct_v = pct, li_v = li, ls_v = ls)],
             by = c("desenlace", "macrozona", "anio"))
  ctrl$fig1_filas <- c(nrow(pr), nrow(a))
  ctrl$fig1_iguales <- with(a, all(eventos == eventos_v & n == n_v &
                                   abs(pct - pct_v) < 1e-9 & abs(li - li_v) < 1e-9 & abs(ls - ls_v) < 1e-9))
  v2 <- fread(file.path(dir_f2, "figura2_trombectomia_por_servicio.csv"), encoding = "UTF-8")
  b2 <- merge(f2[, .(servicio_salud_res, eventos, n, pct)], v2[, .(servicio_salud_res, eventos_v = eventos, n_v = n, pct_v = pct)],
              by = "servicio_salud_res")
  ctrl$fig2_filas <- c(nrow(f2), nrow(b2))
  ctrl$fig2_iguales <- with(b2, all(eventos == eventos_v & n == n_v & abs(pct - pct_v) < 1e-9))
  # el orden de los servicios es el mismo (orden de la versión vigente: por pct y n)
  ctrl$fig2_mismo_orden <- identical(f2$servicio_salud_res, v2[order(pct, n), servicio_salud_res])
}
ctrl$fig2_orden_dibujado_ok <- identical(as.character(orden_dibujado), levels(f2$ss_lab))
ctrl$fig2_servicios_arriba_abajo <- paste(rev(as.character(f2$servicio_salud_res)), collapse = " > ")
if (!is.na(dir_prev)) {   # versión entregada antes (mismas columnas que figura1_datos.csv / figura2_datos.csv)
  p1v <- fread(file.path(dir_prev, "figura1_datos.csv"), encoding = "UTF-8")
  k1 <- c("desenlace", "macrozona", "anio")
  a1 <- merge(pr[, .(desenlace, macrozona = as.character(macrozona), anio, eventos, n, pct, li, ls)],
              p1v[, .(desenlace, macrozona, anio, eventos_v = eventos, n_v = n, pct_v = pct, li_v = li, ls_v = ls)], by = k1)
  ctrl$fig1_vs_anterior_filas <- c(nrow(pr), nrow(p1v), nrow(a1))
  ctrl$fig1_vs_anterior_iguales <- nrow(a1) == nrow(pr) && with(a1, all(eventos == eventos_v & n == n_v &
    abs(pct - pct_v) < 1e-9 & abs(li - li_v) < 1e-9 & abs(ls - ls_v) < 1e-9))
  p2v <- fread(file.path(dir_prev, "figura2_datos.csv"), encoding = "UTF-8")
  a2 <- merge(f2[, .(servicio_salud_res, eventos, n, pct, li, ls, centro)],
              p2v[, .(servicio_salud_res, eventos_v = eventos, n_v = n, pct_v = pct, li_v = li, ls_v = ls, centro_v = centro)],
              by = "servicio_salud_res")
  ctrl$fig2_vs_anterior_filas <- c(nrow(f2), nrow(p2v), nrow(a2))
  ctrl$fig2_vs_anterior_iguales <- nrow(a2) == 29 && with(a2, all(eventos == eventos_v & n == n_v & centro == centro_v &
    abs(pct - pct_v) < 1e-9 & abs(li - li_v) < 1e-9 & abs(ls - ls_v) < 1e-9))
  ctrl$fig2_vs_anterior_mismo_orden <- identical(as.character(f2$servicio_salud_res), p2v$servicio_salud_res)
  ctrl$fig2_atipicos_antes <- paste(sort(p2v[atipico == TRUE, servicio_salud_res]), collapse = ", ")
}
ctrl$fig2_atipicos_ahora <- paste(sort(f2[atipico == TRUE, servicio_salud_res]), collapse = ", ")
ctrl$fig1_n_episodios_total <- sum(nrow_lab$N)
ctrl$macrozonas_te_menos_10 <- paste(ev_te$macrozona, ev_te$ev, collapse = "; ")
print(ctrl)
saveRDS(ctrl, file.path(out, "control_figuras.rds"))
capture.output(print(ctrl), file = file.path(out, "control_figuras.txt"))
