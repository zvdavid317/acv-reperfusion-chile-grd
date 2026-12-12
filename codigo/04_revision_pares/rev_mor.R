# =============================================================================
# Revisión RChNP — Punto 1: OR mediana (MOR) con IC 95% de perfil, cuatro modelos
# Uso: LANG=C.UTF-8 Rscript rev_mor.R <base_analitica.csv> <dir_scripts> <dir_salida>
#
# Modelos (especificación sin cambios):
#   Cualquier reperfusión (fase 2, análisis principal, 86.091 episodios):
#     R1 sin macrozona : rep_any ~ grupo_edad + sexo + anio_f + charlson_cat + (1 | ss)   [MOR 1,62]
#     R2 con macrozona : rep_any ~ macro_ref + grupo_edad + sexo + anio_f + charlson_cat + (1 | ss) [1,55]
#   Trombectomía (fase 5, A1):
#     T1 (A1a) sin covariable de servicio: te ~ grupo_edad + sexo + anio_f + charlson_cat + (1 | ss) [7,07]
#     T2 (A1b) con centro propio        : te ~ centro_te + grupo_edad + sexo + anio_f + charlson_cat + (1 | ss) [4,10]
# Todos: glmer binomial, cuadratura de Gauss-Hermite adaptativa de 10 puntos (bobyqa, maxfun 2e5)
# sobre patrones de covariables agregados; IC 95% de perfil de verosimilitud para sigma (theta),
# elevado al cuadrado; MOR = exp(0,6745·√(2σ²)) aplicada a σ² y a sus dos límites.
# Fase 5 usaba Laplace solo si AGHQ no convergía; se mantiene esa regla (ajustar()).
# =============================================================================
args <- commandArgs(trailingOnly = TRUE)
f_in <- args[1]; dir_s <- args[2]; out <- args[3]
dir.create(out, recursive = TRUE, showWarnings = FALSE)
source(file.path(dir_s, "rev_comun.R"))
suppressPackageStartupMessages(library(lme4))
t0 <- Sys.time()

CTRL <- glmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 2e5))
ajustar <- function(f, ag) {          # = fase5_analisis.R
  m <- tryCatch(glmer(f, data = ag, family = binomial, nAGQ = 10, control = CTRL),
                error = function(e) NULL)
  metodo <- "AGHQ 10 puntos"
  if (is.null(m) || length(m@optinfo$conv$lme4$messages)) {
    cat("  AGHQ no convergió; se usa aproximación de Laplace\n")
    m <- glmer(f, data = ag, family = binomial, nAGQ = 1, control = CTRL); metodo <- "Laplace"
  }
  attr(m, "metodo") <- metodo; m
}
sigma2_ic <- function(m) {            # = fase 2 (ci_sig) y fase 5 (sigma_ic): perfil de theta, al cuadrado
  ci <- tryCatch(confint(m, parm = "theta_", method = "profile", oldNames = FALSE),
                 error = function(e) matrix(NA_real_, 1, 2))
  as.numeric(ci[1, ])^2
}
resumen <- function(m, id, desc, publicado) {
  s2 <- VarCorr(m)$ss[1]
  cat(sprintf("  %s: sigma2 = %.4f; perfilando...\n", id, s2))
  ci <- sigma2_ic(m)
  data.table(id = id, modelo = desc, sigma2 = s2, sigma2_li = ci[1], sigma2_ls = ci[2],
             mor = mor(s2), mor_li = mor(ci[1]), mor_ls = mor(ci[2]), metodo = attr(m, "metodo"),
             conv = paste(m@optinfo$conv$lme4$messages, collapse = "; "),
             mor_publicado = publicado)
}

# --- Cualquier reperfusión (fase 2)
ag_r <- x[, .(ev = sum(rep_any), n = .N), by = .(ss, macro_ref, grupo_edad, sexo, anio_f, charlson_cat)]
ag_r[, no_ev := n - ev]
cat("Cualquier reperfusión:", sum(ag_r$n), "episodios,", sum(ag_r$ev), "eventos,", nrow(ag_r), "celdas\n")
r1 <- ajustar(cbind(ev, no_ev) ~ grupo_edad + sexo + anio_f + charlson_cat + (1 | ss), ag_r)
r2 <- ajustar(cbind(ev, no_ev) ~ macro_ref + grupo_edad + sexo + anio_f + charlson_cat + (1 | ss), ag_r)
p_macro <- anova(r1, r2)$`Pr(>Chisq)`[2]            # antes del perfil (fase 5: el perfil altera el estado)
or_r2 <- fixef(r2)[grep("^macro_ref", names(fixef(r2)))]
# --- Trombectomía (fase 5, A1a/A1b)
ag_t <- x[, .(ev = sum(te), n = .N), by = .(ss, centro_te, grupo_edad, sexo, anio_f, charlson_cat)]
ag_t[, no_ev := n - ev]
cat("Trombectomía:", sum(ag_t$n), "episodios,", sum(ag_t$ev), "eventos,", nrow(ag_t), "celdas\n")
t1 <- ajustar(cbind(ev, no_ev) ~ grupo_edad + sexo + anio_f + charlson_cat + (1 | ss), ag_t)
t2 <- ajustar(cbind(ev, no_ev) ~ centro_te + grupo_edad + sexo + anio_f + charlson_cat + (1 | ss), ag_t)
b <- fixef(t2)["centro_te"]; se <- sqrt(vcov(t2)["centro_te", "centro_te"])
or_centro <- c(exp(b), exp(b - 1.96 * se), exp(b + 1.96 * se))
p_centro <- anova(t1, t2)$`Pr(>Chisq)`[2]

res <- rbind(
  resumen(r1, "R1", "Cualquier reperfusión, sin macrozona", 1.62),
  resumen(r2, "R2", "Cualquier reperfusión, con macrozona", 1.55),
  resumen(t1, "T1", "Trombectomía, sin covariable de servicio (A1a)", 7.07),
  resumen(t2, "T2", "Trombectomía, con centro propio (A1b)", 4.10))
res[, pcv := c(NA, 1 - sigma2[2] / sigma2[1], NA, 1 - sigma2[4] / sigma2[3])]
res[, coincide_publicado := round(mor, 2) == mor_publicado]
fwrite(res, file.path(out, "mor_cuatro_modelos.csv"))
extra <- data.table(cifra = c("p_global_macrozona", "or_centro_te", "or_centro_te_li", "or_centro_te_ls",
                              "p_rv_centro_te", "minutos"),
                    valor = c(p_macro, or_centro, p_centro, as.numeric(difftime(Sys.time(), t0, units = "mins"))))
fwrite(extra, file.path(out, "mor_cifras_complementarias.csv"))
print(res); print(extra)
sessionInfo()
