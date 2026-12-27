# =============================================================================
# 05_sensibilidad.R — FASE 4: sensibilidad del primario y de los secundarios
#  S1  Excluir PSICO = SI con 0 controles
#  S2  Excluir 7–9 sesiones y banderas de plausibilidad (Fase 1)
#  S3  Añadir controles prenatales (rcs, 3 nodos)
#  S4  Escenarios extremos de faltantes (desenlaces con faltante ≥ 5 % o diferencial)
#  S5  Valor E (EValue) para la RP y el límite del IC
#  S6  Tipping-point por nuliparidad no medida (SENSIBILIDAD PRINCIPAL; solo primario)
#  S7  Bayes (brms + cmdstanr), solo primario
#  S8  Primario restringido a edad < 20 años (si < 100 eventos: solo descriptivo)
#  S9  Subgrupo Z35.6 (primigesta muy joven): descriptivo
#  S10 Inclusión de los 137 con tipo de nacimiento no registrado
#  S11 OASIS (exploratorio) con el conjunto de ajuste completo
# =============================================================================
source("scripts/00_funciones.R")
# Factor de sesgo común a la Figura 3 y a la cuadrícula de escenarios.
factor_nuliparidad <- function(p0, p1, rr) (1 + p1 * (rr - 1)) / (1 + p0 * (rr - 1))

exportar_cuadricula_tipping <- function(pr) {
  stopifnot("Modelo primario P2: 17.612 casos completos" =
              nrow(pr) == 1L && pr$N == 17612L && pr$N_no + pr$N_si == pr$N)
  peso_expuestas <- pr$N_si / pr$N
  delta_pp <- (-400:400) / 10
  escenarios <- tidyr::expand_grid(prevalencia_global = c(0.40, 0.50, 0.53, 0.60),
                                  RR_nuliparidad_cesarea = c(1.5, 2.0, 2.45, 3.0))
  umbral <- function(cumple, delta) {
    if (any(cumple)) sprintf("%.1f", max(delta[cumple])) else "No alcanzado en el rango factible"
  }
  salida <- escenarios |> rowwise() |> mutate(
    resultado = list({
      p0 <- prevalencia_global - peso_expuestas * delta_pp / 100
      p1 <- p0 + delta_pp / 100
      factible <- p0 >= 0 & p0 <= 1 & p1 >= 0 & p1 <= 1
      stopifnot(any(factible), all(p0[factible] >= 0 & p0[factible] <= 1 &
                                   p1[factible] >= 0 & p1[factible] <= 1))
      delta <- delta_pp[factible]
      sesgo <- factor_nuliparidad(p0[factible], p1[factible], RR_nuliparidad_cesarea)
      tibble(
        Delta_IC_incluye_1_pp = umbral(delta <= 0 & pr$RP_aj_li / sesgo <= 1 &
                                         pr$RP_aj_ls / sesgo >= 1, delta),
        Delta_RP_cruza_1_pp = umbral(delta <= 0 & pr$RP_aj / sesgo >= 1, delta),
        Delta_factible_min_pp = min(delta), Delta_factible_max_pp = max(delta),
        Delta_excluidos = sum(!factible)
      )
    })
  ) |> ungroup() |> unnest(resultado)
  referencia <- salida |> filter(prevalencia_global == 0.53, RR_nuliparidad_cesarea == 2.45)
  stopifnot("Escenario 0,53 × 2,45: umbrales de −9,4 y −20,0 pp" =
              nrow(referencia) == 1L &&
              referencia$Delta_IC_incluye_1_pp == "-9.4" &&
              referencia$Delta_RP_cruza_1_pp == "-20.0")
  write_excel_csv(salida, file.path(DIR_CSV, "05_tipping_cuadricula.csv"))
  invisible(salida)
}

# Ejecuta solo la cuadrícula nueva a partir del ajuste ya guardado.
if ("--solo-tipping-cuadricula" %in% commandArgs(trailingOnly = TRUE)) {
  ajustados <- readRDS("bases_derivadas/RESULTADOS_04_MODELOS.rds")$res
  exportar_cuadricula_tipping(filter(ajustados, Variable == "CESAREA", Población == "P2"))
  quit(save = "no")
}

suppressPackageStartupMessages({ library(EValue); library(brms); library(posterior); library(bayesplot) })
set.seed(20184)
dat  <- readRDS(F_DAT); spec <- readRDS(F_SPEC); est <- spec$est; AJ <- spec$AJUSTE
r04  <- readRDS("bases_derivadas/RESULTADOS_04_MODELOS.rds")$res
d03  <- readRDS("bases_derivadas/RESULTADOS_03_DESCRIPTIVOS.rds")
pob_de <- function(e, d = dat, pob = e$pob) d[[pob]] & (e$var != "APGAR5_MENOR7" | !(d$ANIO %in% 2021))
PRINC <- est |> filter(Jerarquía != "Exploratorio")
S <- list()
fila <- function(e, esc, r) bind_cols(tibble(Jerarquía = e$Jerarquía, Desenlace = e$Desenlace, Escenario = esc), r)

# ---- S0 (referencia), S1, S2, S3, S10 ------------------------------------------
for (i in seq_len(nrow(PRINC))) {
  e <- PRINC[i, ]; d <- dat[pob_de(e), ]; set <- AJ[[e$ajuste]]
  S[[length(S) + 1]] <- fila(e, "Principal", ajustar_rp(d, e$var, set))
  S[[length(S) + 1]] <- fila(e, "S1: excluye PSICO = SI con 0 controles", ajustar_rp(d |> filter(!FLAG_PSICO_SI_0CTRL), e$var, set))
  S[[length(S) + 1]] <- fila(e, "S2: excluye 7–9 sesiones y banderas de plausibilidad",
    ajustar_rp(d |> filter(!SESIONES_ATIPICAS_7_9, !FLAG_EG_FUERA_20_44 %in% TRUE, !FLAG_PESO_Z4 %in% TRUE), e$var, set))
  S[[length(S) + 1]] <- fila(e, "S3: + controles prenatales (rcs, 3 nodos)", ajustar_rp(d, e$var, c(set, "rcs(CONTROLES, 3)")))
  S[[length(S) + 1]] <- fila(e, "S10: incluye 137 con tipo de nacimiento no registrado",
    ajustar_rp(dat[pob_de(e, pob = paste0(e$pob, "_S137")), ], e$var, set))
}

# ---- S4: faltantes extremos ----------------------------------------------------
fd <- d03$faltante_diferencial
f_all <- sapply(PRINC$var, function(v) { e <- PRINC[PRINC$var == v, ]; mean(is.na(dat[[v]][pob_de(e)])) })
s4_vars <- PRINC$var[f_all >= 0.05 | PRINC$Desenlace %in% fd$Desenlace[fd$diferencial]]
for (v in s4_vars) {
  e <- PRINC[PRINC$var == v, ]; d <- dat[pob_de(e), ]; set <- AJ[[e$ajuste]]
  for (k in 0:1) {
    d2 <- d; d2[[v]][is.na(d2[[v]])] <- k
    S[[length(S) + 1]] <- fila(e, sprintf("S4: todos los faltantes = %d", k), ajustar_rp(d2, v, set))
  }
}

# ---- S11: OASIS con conjunto completo -------------------------------------------
eo <- est |> filter(var == "OASIS")
S[[length(S) + 1]] <- fila(eo, "Principal (ajuste reducido)", ajustar_rp(dat[pob_de(eo), ], "OASIS", AJ$OASIS_R))
S[[length(S) + 1]] <- fila(eo, "S11: conjunto de ajuste completo", ajustar_rp(dat[pob_de(eo), ], "OASIS", AJ$OTROS))

# ---- S8: primario en edad < 20 ---------------------------------------------------
ep <- est |> filter(Jerarquía == "Primario"); dp <- dat[pob_de(ep), ]
d20 <- dp |> filter(EDAD_FINAL < 20, !is.na(CESAREA))
ev20 <- sum(d20$CESAREA == 1)
if (ev20 >= 100) {
  S[[length(S) + 1]] <- fila(ep, "S8: edad al parto < 20 años", ajustar_rp(dp |> filter(EDAD_FINAL < 20), "CESAREA", AJ$P2))
}
S8_desc <- d20 |> group_by(PSICO) |> summarise(n = sum(CESAREA == 1), N = n()) |> mutate(eventos_total = ev20,
  modelo = ifelse(ev20 >= 100, "Ajustado (≥ 100 eventos)", "Solo descriptivo (< 100 eventos)"))

# ---- S9: Z35.6 -----------------------------------------------------------------
S9_desc <- dp |> filter(Z356, !is.na(CESAREA)) |> group_by(PSICO) |> summarise(n = sum(CESAREA == 1), N = n())

SENS <- bind_rows(S)

# ---- S5: valor E -----------------------------------------------------------------
ev_fun <- function(rr, lo, hi) { x <- evalues.RR(rr, lo, hi); c(E_punto = x["E-values", "point"],
  E_IC = suppressWarnings(as.numeric(na.omit(x["E-values", c("lower", "upper")]))[1])) }
EVAL <- SENS |> filter(Escenario %in% c("Principal", "Principal (ajuste reducido)")) |> rowwise() |>
  mutate(E = list(ev_fun(RP_aj, RP_aj_li, RP_aj_ls)), E_punto = E[["E_punto"]], E_IC = E[["E_IC"]]) |>
  ungroup() |> select(Jerarquía, Desenlace, RP_aj, RP_aj_li, RP_aj_ls, E_punto, E_IC)
EVAL$E_IC[EVAL$RP_aj_li <= 1 & EVAL$RP_aj_ls >= 1] <- 1   # IC incluye 1

# ---- S6: tipping-point por nuliparidad ---------------------------------------------
# Factor de sesgo para un confusor binario U (nuliparidad) sin modificación de efecto:
#   B = [1 + p1 (RR_UY − 1)] / [1 + p0 (RR_UY − 1)],  RP_corr = RP_obs / B
# p1 = P(U | SI), p0 = P(U | NO); Δ = p1 − p0; p̄ = w1·p1 + (1 − w1)·p0 (w1 = fracción SI).
F_VOGEL <- "parametros/vogel2015_robson.csv"
vog <- read_csv(F_VOGEL, show_col_types = FALSE)
vogel_ok <- all(c("tamano_pct", "cesarea_pct") %in% names(vog)) && all(!is.na(vog$tamano_pct)) && all(!is.na(vog$cesarea_pct))
stopifnot(vogel_ok)
pr <- r04 |> filter(Variable == "CESAREA", Población == "P2")
exportar_cuadricula_tipping(pr)
w1 <- pr$N_si / pr$N
g12 <- vog |> filter(robson_grupo %in% 1:2); g34 <- vog |> filter(robson_grupo %in% 3:4)
cs12 <- sum(g12$tamano_pct * g12$cesarea_pct) / sum(g12$tamano_pct)   # tasa ponderada por tamaño
cs34 <- sum(g34$tamano_pct * g34$cesarea_pct) / sum(g34$tamano_pct)
RR_UY <- cs12 / cs34
pbar  <- sum(g12$tamano_pct) / sum(vog$tamano_pct)
FUENTE_VOGEL <- "Vogel et al. 2015 (doi:10.1016/S2214-109X(15)70094-X), Figura 2 A–B, WHOMCS 2010–11, IDH alto/muy alto (transcrito por el investigador)"
VOGEL_PAR <- tibble(parametro = c("Tasa de cesárea G1+G2 (%)", "Tasa de cesárea G3+G4 (%)", "RR nuliparidad→cesárea",
                                  "Nuliparidad (G1+G2)/(G1+G2+G3+G4)", "Fracción PSICO = SI en P2 (w1)"),
                    valor = c(cs12, cs34, RR_UY, pbar, w1), fuente = c(rep(FUENTE_VOGEL, 4), "04_resultados_modelos.csv"))
bias_rp <- function(Delta, lim) { p0 <- pbar - w1 * Delta; p1 <- p0 + Delta
  lim / factor_nuliparidad(p0, p1, RR_UY) }
TIP <- tibble(RR_UY = RR_UY, pbar = pbar, fuente = FUENTE_VOGEL, Delta = round(seq(-0.40, 0.40, by = 0.001), 4)) |>
  mutate(p0 = pbar - w1 * Delta, p1 = p0 + Delta, factible = p0 >= 0 & p1 <= 1 & p1 >= 0 & p0 <= 1,
         B = factor_nuliparidad(p0, p1, RR_UY),
         RP_corr = pr$RP_aj / B, li_corr = pr$RP_aj_li / B, ls_corr = pr$RP_aj_ls / B) |>
  filter(factible)
raiz <- function(lim) tryCatch(uniroot(function(D) bias_rp(D, lim) - 1, c(-0.40, 0))$root, error = function(e) NA)
TIP_punto <- tibble(RR_UY = RR_UY, pbar = pbar, fuente = FUENTE_VOGEL, sentido = "SI con menos nulíparas",
  Delta_IC_incluye_1 = { x <- TIP$Delta[TIP$Delta <= 0 & TIP$li_corr <= 1 & TIP$ls_corr >= 1]; if (length(x)) max(x) else NA },
  Delta_RP_cruza_1   = { x <- TIP$Delta[TIP$Delta <= 0 & TIP$RP_corr >= 1]; if (length(x)) max(x) else NA },
  Delta_IC_exacto = raiz(pr$RP_aj_ls), Delta_RP_exacto = raiz(pr$RP_aj)) |>
  bind_rows(tibble(RR_UY = RR_UY, pbar = pbar, fuente = FUENTE_VOGEL, sentido = "SI con más nulíparas",
                   Delta_IC_incluye_1 = NA, Delta_RP_cruza_1 = NA, Delta_IC_exacto = NA, Delta_RP_exacto = NA))

tp1 <- TIP_punto[1, ]
g_tip <- ggplot(TIP, aes(Delta * 100, RP_corr)) +
  geom_hline(yintercept = 1, linetype = 2, colour = "grey40") +
  geom_hline(yintercept = pr$RP_aj, colour = "grey60", linewidth = .3) +
  geom_ribbon(aes(ymin = li_corr, ymax = ls_corr), fill = "#2B6CB0", alpha = .18) +
  geom_line(colour = "#2B6CB0", linewidth = .7) +
  geom_vline(xintercept = 100 * c(tp1$Delta_IC_incluye_1, tp1$Delta_RP_cruza_1), linetype = 3, colour = "#C05621") +
  annotate("label", x = 100 * tp1$Delta_IC_incluye_1, y = max(TIP$ls_corr) * 0.98, size = 2.3, hjust = 0,
           label = paste0("IC incluye 1: Δ = ", dec(100 * tp1$Delta_IC_incluye_1, 1))) +
  annotate("label", x = 100 * tp1$Delta_RP_cruza_1, y = max(TIP$ls_corr) * 0.90, size = 2.3, hjust = 1,
           label = paste0("RP = 1: Δ = ", dec(100 * tp1$Delta_RP_cruza_1, 1))) +
  scale_x_continuous(breaks = seq(-40, 40, 10)) +
  scale_y_continuous(labels = function(x) sub(".", ",", format(x), fixed = TRUE)) +
  labs(x = "Diferencia de prevalencia de nuliparidad, PSICO SI − NO (puntos porcentuales)",
       y = "RP de cesárea corregida (IC 95 %)",
       title = "Figura S2. Tipping-point por nuliparidad no medida (desenlace primario, P2)",
       subtitle = str_wrap(paste0("RR nuliparidad→cesárea = ", dec(RR_UY, 2), "; nuliparidad global = ", pct(pbar, 1),
                                  " % (Vogel et al. 2015, Figura 2, WHOMCS 2010–11, IDH alto/muy alto). Línea gris: RP ajustada observada (",
                                  dec(pr$RP_aj), "). Factor de sesgo de un confusor binario; rejilla Δ = −40 a +40, pasos de 0,1."), 125)) +
  theme_minimal(base_size = 8) + theme(panel.grid.minor = element_blank())
save_fig(g_tip, "FigS2_QBA_tipping_point", 8, 4.2)

# ---- S7: Bayes (brms), solo primario ------------------------------------------------
db <- dp[complete.cases(dp[, c("CESAREA", "PSICO", vars_de(AJ$P2))]), ]
k <- Hmisc::rcspline.eval(db$EDAD_FINAL, nk = 3, knots.only = TRUE)
B_e <- Hmisc::rcspline.eval(db$EDAD_FINAL, knots = k, inclx = TRUE)
db$EDAD_s1 <- (B_e[, 1] - mean(B_e[, 1])) / 10; db$EDAD_s2 <- (B_e[, 2] - mean(B_e[, 2])) / 10
priors <- c(prior(normal(0, 0.35), class = b, coef = PSICOSI),
            prior(normal(0, 1), class = b),
            prior(student_t(3, 0, 2.5), class = Intercept))
fit <- brm(CESAREA ~ PSICO + EDAD_s1 + EDAD_s2 + INSTRUCCION + ESTADO_CIVIL + AFILIACION + GRUPO_CULTURAL + ANIO_F,
           data = db, family = poisson(link = "log"), prior = priors, backend = "cmdstanr",
           chains = 4, iter = 2000, warmup = 1000, cores = 4, seed = 20184, refresh = 0,
           file = "bases_derivadas/brms_cesarea_P2", file_refit = "on_change")
dr <- as_draws_df(fit)
rp_post <- exp(dr$b_PSICOSI)
smm <- summarise_draws(as_draws_df(fit), "rhat", "ess_bulk", "ess_tail")
np_ <- nuts_params(fit)
BAYES <- tibble(
  N = nrow(db), prior_logRP = "normal(0; 0,35)", prior_otros = "normal(0; 1) coeficientes; student_t(3; 0; 2,5) intercepto",
  RP_mediana = median(rp_post), RP_CrI_li = quantile(rp_post, .025), RP_CrI_ls = quantile(rp_post, .975),
  P_RP_lt_090 = mean(rp_post < 0.90), P_RP_lt_1 = mean(rp_post < 1),
  Rhat_max = max(smm$rhat, na.rm = TRUE), ESS_bulk_min = min(smm$ess_bulk, na.rm = TRUE),
  ESS_tail_min = min(smm$ess_tail, na.rm = TRUE),
  divergencias = sum(np_$Value[np_$Parameter == "divergent__"]),
  Rhat_PSICO = smm$rhat[smm$variable == "b_PSICOSI"], ESS_bulk_PSICO = smm$ess_bulk[smm$variable == "b_PSICOSI"],
  ESS_tail_PSICO = smm$ess_tail[smm$variable == "b_PSICOSI"])
g_pp <- pp_check(fit, type = "stat_grouped", stat = "mean", group = "PSICO", ndraws = 1000) +
  labs(title = "Figura S3. Comprobación predictiva posterior: proporción de cesáreas por grupo",
       subtitle = "Histograma: proporción replicada (1000 extracciones); línea: proporción observada") +
  scale_x_continuous(labels = function(x) dec(x, 2)) +
  theme_minimal(base_size = 8)
save_fig(g_pp, "FigS3_ppcheck_bayes", 7, 3.6)

# ---- Guardar --------------------------------------------------------------------
OUT <- list(sensibilidad = SENS, evalues = EVAL, tipping = TIP, tipping_umbral = TIP_punto,
            S8_menor20 = S8_desc, S9_Z356 = S9_desc, bayes = BAYES,
            vogel_parametros = vog, vogel_derivados = VOGEL_PAR)
for (k2 in names(OUT)) write_excel_csv(OUT[[k2]], file.path(DIR_CSV, paste0("05_", k2, ".csv")))
saveRDS(OUT, "bases_derivadas/RESULTADOS_05_SENSIBILIDAD.rds")
writeLines(capture.output(sessionInfo()), "productos/sessionInfo_05_sensibilidad.txt")
log_cambio(c("- 05_sensibilidad.R: S1–S11; tipping-point = sensibilidad principal; Bayes brms (cmdstanr) en el primario.",
             sprintf("- S6 con Vogel 2015 (Figura 2, WHOMCS, IDH alto/muy alto; transcripción del investigador): RR = %.4f; nuliparidad = %.4f; rejilla 0,1 puntos.", RR_UY, pbar),
             "- Salidas: productos/csv/05_*.csv; bases_derivadas/RESULTADOS_05_SENSIBILIDAD.rds; brms_cesarea_P2.rds"))
cat("OK 05\n")
print(SENS |> transmute(Desenlace, Escenario, N, eventos, RPa = ic(RP_aj, RP_aj_li, RP_aj_ls), DR = ic(DR_aj, DR_aj_li, DR_aj_ls, 1)), n = 50, width = 200)
print(EVAL); print(TIP_punto, n = 40); print(S8_desc); print(S9_desc); print(t(BAYES))
