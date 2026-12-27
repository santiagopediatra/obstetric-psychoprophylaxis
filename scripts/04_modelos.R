# =============================================================================
# 04_modelos.R — FASE 3b: RP cruda y ajustada (Poisson, varianza robusta HC0),
# DR ajustada por estandarización (marginaleffects), dosis-respuesta (rcs, 3 nodos)
# y diagnósticos. Sin stepwise ni selección por p-valor.
# =============================================================================
source("scripts/00_funciones.R")
set.seed(20183)
dat  <- readRDS(F_DAT); spec <- readRDS(F_SPEC); est <- spec$est; AJ <- spec$AJUSTE

pob_de <- function(e, d = dat) d[[e$pob]] & (e$var != "APGAR5_MENOR7" | !(d$ANIO %in% 2021))

res <- lapply(seq_len(nrow(est)), function(i) {
  e <- est[i, ]
  r <- ajustar_rp(dat[pob_de(e), ], e$var, AJ[[e$ajuste]])
  bind_cols(e |> select(Jerarquía, Desenlace, Variable = var, Población = pob, Ajuste = ajuste), r)
}) |> bind_rows()

# Diagnóstico de celdas escasas por covariable (eventos por categoría)
celdas <- lapply(seq_len(nrow(est)), function(i) {
  e <- est[i, ]; d <- dat[pob_de(e), ]; d <- d[!is.na(d[[e$var]]), ]
  vs <- c("PSICO", intersect(vars_de(AJ[[e$ajuste]]), names(d)))
  lapply(vs, function(v) {
    x <- d[[v]]; if (!(is.factor(x) || is.logical(x))) return(NULL)
    tibble(Desenlace = e$Desenlace, Variable = v, Categoría = as.character(sort(unique(na.omit(x)))),
           eventos = as.vector(tapply(d[[e$var]] == 1, x, sum)[as.character(sort(unique(na.omit(x))))]),
           no_eventos = as.vector(tapply(d[[e$var]] == 0, x, sum)[as.character(sort(unique(na.omit(x))))]))
  }) |> bind_rows()
}) |> bind_rows() |> mutate(escasa = eventos < 10 | no_eventos < 10)

# Dosis-respuesta: primario y secundarios (exploratorio)
dosis <- lapply(which(est$Jerarquía != "Exploratorio"), function(i) {
  e <- est[i, ]; r <- dosis_rcs(dat[pob_de(e), ], e$var, AJ[[e$ajuste]])
  list(Desenlace = e$Desenlace, r = r)
})
dosis_curvas <- bind_rows(lapply(dosis, function(z) z$r$curva |> mutate(Desenlace = z$Desenlace)))
dosis_hist   <- bind_rows(lapply(dosis, function(z) z$r$hist |> mutate(Desenlace = z$Desenlace)))
dosis_resumen <- bind_rows(lapply(dosis, function(z) tibble(Desenlace = z$Desenlace, N = z$r$N, eventos = z$r$eventos,
  nodos = paste(z$r$nodos, collapse = ", "), p_global = z$r$p_global, p_nolineal = z$r$p_nolineal)))

diag <- res |> transmute(Jerarquía, Desenlace, N, eventos, parametros, EPV, convergio, iter,
                         max_ajustado, n_ajustado_gt1, regla10,
                         celdas_escasas = sapply(Desenlace, function(d) {
                           x <- celdas |> filter(Desenlace == d, escasa)
                           if (nrow(x)) paste(paste0(x$Variable, "=", x$Categoría), collapse = "; ") else "Ninguna" }))

write_excel_csv(res, file.path(DIR_CSV, "04_resultados_modelos.csv"))
write_excel_csv(celdas, file.path(DIR_CSV, "04_celdas_por_categoria.csv"))
write_excel_csv(diag, file.path(DIR_CSV, "04_diagnosticos.csv"))
write_excel_csv(dosis_curvas, file.path(DIR_CSV, "04_dosis_curvas.csv"))
write_excel_csv(dosis_hist, file.path(DIR_CSV, "04_dosis_histograma.csv"))
write_excel_csv(dosis_resumen, file.path(DIR_CSV, "04_dosis_resumen.csv"))
saveRDS(list(res = res, celdas = celdas, diag = diag, dosis_curvas = dosis_curvas, dosis_hist = dosis_hist,
             dosis_resumen = dosis_resumen), "bases_derivadas/RESULTADOS_04_MODELOS.rds")
writeLines(capture.output(sessionInfo()), "productos/sessionInfo_04_modelos.txt")
log_cambio(c("- 04_modelos.R: Poisson log, varianza HC0; DR por avg_comparisons (HC0); dosis rcs(SESIONES 0–6+, 3 nodos).",
             "- Salidas: productos/csv/04_*.csv; bases_derivadas/RESULTADOS_04_MODELOS.rds"))
cat("OK 04\n")
print(res |> transmute(Desenlace, N, n_si, N_si, n_no, N_no, RPc = ic(RP_cruda, RP_cruda_li, RP_cruda_ls),
                       RPa = ic(RP_aj, RP_aj_li, RP_aj_ls), DR = ic(DR_aj, DR_aj_li, DR_aj_ls, 1)), width = 200)
print(diag |> select(Desenlace, EPV, convergio, max_ajustado, n_ajustado_gt1, regla10, celdas_escasas), width = 250)
print(dosis_resumen)
