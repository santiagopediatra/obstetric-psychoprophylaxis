# =============================================================================
# 07_paquete_redaccion.R — FASE 5: paquete de hechos y cifras para la redacción
# de Métodos y Resultados (NO redacta el manuscrito).
#  - productos/FICHA_METODOS.docx       hechos de Métodos en viñetas
#  - productos/CIFRAS_RESULTADOS.docx   una fila por cifra, con su fuente
#  - productos/resultados.csv           ídem (separador ';', decimales con coma)
#  - productos/csv/07_A3_dosis.csv      definición operativa de la dosis-respuesta
#  - productos/csv/07_QC_*.csv          control de calidad (discrepancias, MD5, búsqueda de nombres)
# Hospital General Docente de Calderón (HGDC), 2018–2023.
# =============================================================================
source("scripts/00_funciones.R")
F_ANA <- "bases_limpias/COHORTE_PSICOPROFILAXIS_2018_2023.rds"
F_MAE <- "bases_limpias/BASE_OBSTETRICA_LIMPIA_2018_2023.rds"
F_RAW <- "CALDERON_TOTAL 2018-2023.csv"
md5_ini <- tools::md5sum(c(F_ANA, F_MAE))

a   <- readRDS(F_ANA); m <- readRDS(F_MAE)
dat <- readRDS(F_DAT); spec <- readRDS(F_SPEC); est <- spec$est; AJ <- spec$AJUSTE
aud <- readRDS("bases_derivadas/AUDITORIA_TABLAS_FASE1.rds")
r03 <- readRDS("bases_derivadas/RESULTADOS_03_DESCRIPTIVOS.rds")
r04 <- readRDS("bases_derivadas/RESULTADOS_04_MODELOS.rds")
r05 <- readRDS("bases_derivadas/RESULTADOS_05_SENSIBILIDAD.rds")
csvp <- function(f) read_csv(file.path(DIR_CSV, f), show_col_types = FALSE)
f2csv <- function(f) read_csv(file.path("productos/fase2_csv", f), show_col_types = FALSE)
flujo <- f2csv("flujo.csv"); estm <- f2csv("estimandos.csv"); defs <- f2csv("definiciones.csv")
regla <- f2csv("regla_agrupacion.csv")
raw_n <- nrow(read_csv(F_RAW, show_col_types = FALSE, col_types = cols(.default = "c"), name_repair = "minimal"))

d1 <- function(x) dec(x, 1); d2 <- function(x) dec(x, 2)
pc <- function(n, N) pct(n / N, 1)

# =============================================================================
# A3. Definición operativa de la dosis-respuesta
# =============================================================================
dres <- r04$dosis_resumen; dcur <- r04$dosis_curvas
A3 <- dcur |> left_join(dres |> select(Desenlace, nodos, N, eventos), by = "Desenlace") |>
  mutate(Sesiones = ifelse(SESIONES == 6, "6+", as.character(SESIONES)),
         Referencia = "0 sesiones", `RP (IC 95 %)` = ic(RP, li, ls)) |>
  select(Desenlace, N, eventos, nodos, Referencia, Sesiones, RP, li, ls, `RP (IC 95 %)`)
write_excel_csv(A3, file.path(DIR_CSV, "07_A3_dosis.csv"))

# =============================================================================
# CIFRAS DE RESULTADOS (una fila por cifra)
# =============================================================================
fila <- function(seccion, indicador, poblacion = "", n = NA, N = NA, p = NA, est = NA, li = NA, ls = NA,
                 fuente = "", dig = 2, est_txt = NULL) {
  tibble(seccion, indicador, poblacion,
         n = ifelse(is.na(n), "", fmtn(n)), N = ifelse(is.na(N), "", fmtn(N)),
         `%` = ifelse(is.na(p), "", pct(p, 1)),
         estimacion = if (!is.null(est_txt)) est_txt else ifelse(is.na(est), "", dec(est, dig)),
         IC_inf = ifelse(is.na(li), "", dec(li, dig)), IC_sup = ifelse(is.na(ls), "", dec(ls, dig)), fuente)
}
C <- list()
# --- Flujo
for (i in seq_len(nrow(flujo))) {
  r <- flujo[i, ]
  if (!is.na(r$N)) C[[length(C) + 1]] <- fila("1. Flujo", r$Paso, "", N = r$N, fuente = "Figura 1; fase2_csv/flujo.csv")
  if (!is.na(r$`n excluidos`)) C[[length(C) + 1]] <- fila("1. Flujo", paste("Excluidos:", r$Exclusión), "", n = r$`n excluidos`,
                                                           fuente = "Figura 1; fase2_csv/flujo.csv")
}
C[[length(C) + 1]] <- fila("1. Flujo", "Filas leídas del CSV crudo (CALDERON_TOTAL 2018-2023.csv) con readr", "", N = raw_n,
                           fuente = "07_paquete_redaccion.R")
# --- Basales (P0)
smd <- csvp("03_smd_P0.csv")
g <- dat$PSICO == "SI"
cont <- function(lbl, x, smdname) {
  bind_rows(lapply(c("SI", "NO"), function(k) { xx <- x[dat$PSICO == k]
    fila("2. Basales (P0)", paste0(lbl, ", media (DE: ", d1(sd(xx, na.rm = TRUE)), ")"), paste("P0, PSICO =", k),
         N = sum(!is.na(xx)), est = mean(xx, na.rm = TRUE), dig = 1, fuente = "Tabla 1; 03_tabla1_P0.csv") })) |>
    bind_rows(fila("2. Basales (P0)", paste("SMD", lbl), "P0", est = smd$SMD[smd$Variable == smdname], dig = 2,
                   fuente = "Tabla 1; 03_smd_P0.csv"))
}
catg <- function(lbl, x, smdname) {
  out <- list()
  for (lv in levels(factor(x))) for (k in c("SI", "NO")) {
    xx <- x[dat$PSICO == k]
    out[[length(out) + 1]] <- fila("2. Basales (P0)", paste0(lbl, ": ", lv), paste("P0, PSICO =", k),
                                   n = sum(xx == lv, na.rm = TRUE), N = sum(!is.na(xx)), p = mean(xx == lv, na.rm = TRUE),
                                   fuente = "Tabla 1; 03_tabla1_P0.csv")
  }
  bind_rows(out, fila("2. Basales (P0)", paste("SMD", lbl), "P0", est = smd$SMD[smd$Variable == smdname], dig = 2,
                      fuente = "Tabla 1; 03_smd_P0.csv"))
}
C[[length(C) + 1]] <- cont("Edad al parto (años)", dat$EDAD_FINAL, "Edad al parto (años)")
C[[length(C) + 1]] <- catg("Instrucción", dat$INSTRUCCION, "Instrucción")
C[[length(C) + 1]] <- catg("Estado civil", dat$ESTADO_CIVIL, "Estado civil")
C[[length(C) + 1]] <- catg("Afiliación", dat$AFILIACION, "Afiliación")
C[[length(C) + 1]] <- catg("Grupo cultural", dat$GRUPO_CULTURAL, "Grupo cultural")
medr <- function(lbl, x, smdname) {
  bind_rows(lapply(c("SI", "NO"), function(k) { xx <- x[dat$PSICO == k]; q <- quantile(xx, c(.5, .25, .75), na.rm = TRUE, type = 7)
    fila("2. Basales (P0)", paste0(lbl, ", mediana [RIC]"), paste("P0, PSICO =", k), N = sum(!is.na(xx)),
         est_txt = sprintf("%s [%s–%s]", round(q[1]), round(q[2]), round(q[3])), fuente = "Tabla 1; 03_tabla1_P0.csv") })) |>
    bind_rows(fila("2. Basales (P0)", paste("SMD", lbl), "P0", est = smd$SMD[smd$Variable == smdname], dig = 2,
                   fuente = "Tabla 1; 03_smd_P0.csv"))
}
C[[length(C) + 1]] <- medr("Controles prenatales (n)", dat$CONTROLES, "Controles prenatales (n)")
C[[length(C) + 1]] <- catg("Año del parto", dat$ANIO_F, "Año del parto")
C[[length(C) + 1]] <- catg("Cesárea previa", factor(ifelse(dat$CESAREA_PREVIA, "Sí", "No")), "Cesárea previa (O34.2/O75.7)")
# --- Desenlaces (reanimación neonatal excluida por registro implausible)
res <- r04$res |> filter(!Desenlace %in% EXCL_DESENLACES)
aj_lab <- c(P2 = "edad (rcs 3), instrucción, estado civil, afiliación, grupo cultural, año",
            OTROS = "edad (rcs 3), instrucción, estado civil, afiliación, grupo cultural, año, cesárea previa",
            OASIS_R = "edad lineal, instrucción, año (3 cat.), cesárea previa")
for (i in seq_len(nrow(res))) {
  r <- res[i, ]; pob <- paste0(r$Población, " (", r$Jerarquía, ")")
  C[[length(C) + 1]] <- bind_rows(
    fila("3. Desenlaces", paste(r$Desenlace, "— eventos/riesgo, PSICO = SI"), pob, n = r$n_si, N = r$N_si, p = r$n_si / r$N_si, fuente = "Tabla 2; 04_resultados_modelos.csv"),
    fila("3. Desenlaces", paste(r$Desenlace, "— eventos/riesgo, PSICO = NO"), pob, n = r$n_no, N = r$N_no, p = r$n_no / r$N_no, fuente = "Tabla 2; 04_resultados_modelos.csv"),
    fila("3. Desenlaces", paste(r$Desenlace, "— RP cruda"), pob, N = r$N, est = r$RP_cruda, li = r$RP_cruda_li, ls = r$RP_cruda_ls, fuente = "Tabla 2; 04_resultados_modelos.csv"),
    fila("3. Desenlaces", paste0(r$Desenlace, " — RP ajustada [", aj_lab[r$Ajuste], "]"), pob, N = r$N, est = r$RP_aj, li = r$RP_aj_li, ls = r$RP_aj_ls, fuente = "Tabla 2; 04_resultados_modelos.csv"),
    fila("3. Desenlaces", paste(r$Desenlace, "— DR ajustada por 100"), pob, N = r$N, est = r$DR_aj, li = r$DR_aj_li, ls = r$DR_aj_ls, dig = 1, fuente = "Tabla 2; 04_resultados_modelos.csv"))
}
# --- Sensibilidad
sens <- r05$sensibilidad
for (i in seq_len(nrow(sens))) {
  r <- sens[i, ]
  C[[length(C) + 1]] <- bind_rows(
    fila("4. Sensibilidad", paste(r$Desenlace, "—", r$Escenario, "— RP ajustada"), "", n = r$eventos, N = r$N, est = r$RP_aj, li = r$RP_aj_li, ls = r$RP_aj_ls, fuente = "Tabla S1a; 05_sensibilidad.csv"),
    fila("4. Sensibilidad", paste(r$Desenlace, "—", r$Escenario, "— DR por 100"), "", N = r$N, est = r$DR_aj, li = r$DR_aj_li, ls = r$DR_aj_ls, dig = 1, fuente = "Tabla S1a; 05_sensibilidad.csv"))
}
for (i in seq_len(nrow(r05$S8_menor20))) { r <- r05$S8_menor20[i, ]
  C[[length(C) + 1]] <- fila("4. Sensibilidad", paste("S8 edad < 20 años — cesáreas, PSICO =", r$PSICO), "P2, edad < 20", n = r$n, N = r$N, p = r$n / r$N, fuente = "Tabla S1e; 05_S8_menor20.csv") }
for (i in seq_len(nrow(r05$S9_Z356))) { r <- r05$S9_Z356[i, ]
  C[[length(C) + 1]] <- fila("4. Sensibilidad", paste("S9 Z35.6 (descriptivo) — cesáreas, PSICO =", r$PSICO), "P2, Z35.6", n = r$n, N = r$N, p = r$n / r$N, fuente = "Tabla S1f; 05_S9_Z356.csv") }
# --- Valor E
for (i in seq_len(nrow(r05$evalues))) { r <- r05$evalues[i, ]
  C[[length(C) + 1]] <- bind_rows(
    fila("5. Valor E", paste(r$Desenlace, "— valor E (estimación)"), "", est = r$E_punto, fuente = "Tabla S1b; 05_evalues.csv"),
    fila("5. Valor E", paste(r$Desenlace, "— valor E (límite del IC)"), "", est = r$E_IC, fuente = "Tabla S1b; 05_evalues.csv")) }
# --- Bayes
B <- r05$bayes
C[[length(C) + 1]] <- bind_rows(
  fila("6. Bayes", "RP posterior (mediana, CrI 95 %)", "P2", N = B$N, est = B$RP_mediana, li = B$RP_CrI_li, ls = B$RP_CrI_ls, fuente = "Tabla S1d; 05_bayes.csv"),
  fila("6. Bayes", "P(RP < 0,90)", "P2", est_txt = f_prob(B$P_RP_lt_090), fuente = "Tabla S1d; 05_bayes.csv"),
  fila("6. Bayes", "R-hat máximo", "P2", est = B$Rhat_max, dig = 3, fuente = "Tabla S1d; 05_bayes.csv"),
  fila("6. Bayes", "ESS bulk mínimo", "P2", est_txt = f_ess(B$ESS_bulk_min), fuente = "Tabla S1d; 05_bayes.csv"),
  fila("6. Bayes", "ESS tail mínimo", "P2", est_txt = f_ess(B$ESS_tail_min), fuente = "Tabla S1d; 05_bayes.csv"),
  fila("6. Bayes", "Divergencias", "P2", est_txt = fmtn(B$divergencias), fuente = "Tabla S1d; 05_bayes.csv"))
# --- Tipping-point (Vogel 2015, Figura 2; transcripción del investigador)
vd <- r05$vogel_derivados
vd_txt <- c(f_pct(vd$valor[1] / 100), f_pct(vd$valor[2] / 100), f_rp(vd$valor[3]), f_pct(vd$valor[4]), f_pct(vd$valor[5]))
vd_lab <- c("Tasa de cesárea G1+G2 (%)", "Tasa de cesárea G3+G4 (%)", "RR nuliparidad→cesárea",
            "Nuliparidad (G1+G2)/(G1+G2+G3+G4) (%)", "Fracción PSICO = SI en P2 (w1, %)")
for (k in seq_len(nrow(vd))) C[[length(C) + 1]] <- fila("7. Tipping-point", paste("Parámetro:", vd_lab[k]), "P2",
  est_txt = vd_txt[k], fuente = "Tabla S1c; 05_vogel_derivados.csv; parametros/vogel2015_robson.csv")
tu <- r05$tipping_umbral
for (i in seq_len(nrow(tu))) { r <- tu[i, ]
  lab <- sprintf("RR %s · nuliparidad global %s %% · %s", f_rp(r$RR_UY), f_pct(r$pbar), r$sentido)
  na_t <- "No se alcanza en ±40"
  C[[length(C) + 1]] <- bind_rows(
    fila("7. Tipping-point", paste(lab, "— Δ (puntos) en que el IC incluye 1, rejilla 0,1"), "P2",
         est_txt = ifelse(is.na(r$Delta_IC_incluye_1), na_t, d1(100 * r$Delta_IC_incluye_1)), fuente = "Tabla S1c; 05_tipping_umbral.csv"),
    fila("7. Tipping-point", paste(lab, "— Δ (puntos) en que el IC incluye 1, raíz exacta"), "P2",
         est_txt = ifelse(is.na(r$Delta_IC_exacto), na_t, d1(100 * r$Delta_IC_exacto)), fuente = "Tabla S1c; 05_tipping_umbral.csv"),
    fila("7. Tipping-point", paste(lab, "— Δ (puntos) en que la RP = 1, rejilla 0,1"), "P2",
         est_txt = ifelse(is.na(r$Delta_RP_cruza_1), na_t, d1(100 * r$Delta_RP_cruza_1)), fuente = "Tabla S1c; 05_tipping_umbral.csv"),
    fila("7. Tipping-point", paste(lab, "— Δ (puntos) en que la RP = 1, raíz exacta"), "P2",
         est_txt = ifelse(is.na(r$Delta_RP_exacto), na_t, d1(100 * r$Delta_RP_exacto)), fuente = "Tabla S1c; 05_tipping_umbral.csv")) }
# --- A1, A2, A3
for (i in seq_len(nrow(r03$A1_via_parto))) { r <- r03$A1_via_parto[i, ]
  C[[length(C) + 1]] <- fila("8. A1 vía del parto", sprintf("%s — vía %s — PSICO = %s", r$Desenlace, r$Via, r$PSICO), r$Población,
                             n = r$n, N = r$N, p = r$p, fuente = "Tabla S5; 03_A1_via_parto.csv") }
pre_ok <- r03$pretermino |> filter(!Desenlace %in% EXCL_DESENLACES)
for (i in seq_len(nrow(pre_ok))) { r <- pre_ok[i, ]
  C[[length(C) + 1]] <- bind_rows(
    fila("9. A2 pretérmino", paste(r$Desenlace, "— PSICO = SI"), paste("Pretérmino,", r$`Población (pretérmino)`), n = r$n_si, N = r$N_si, p = r$n_si / r$N_si, fuente = "Tabla S7; 03_pretermino.csv"),
    fila("9. A2 pretérmino", paste(r$Desenlace, "— PSICO = NO"), paste("Pretérmino,", r$`Población (pretérmino)`), n = r$n_no, N = r$N_no, p = r$n_no / r$N_no, fuente = "Tabla S7; 03_pretermino.csv")) }
for (i in seq_len(nrow(A3))) { r <- A3[i, ]
  if (r$Sesiones == "0") next
  C[[length(C) + 1]] <- fila("10. A3 dosis (exploratorio)", sprintf("%s — %s sesiones frente a 0 (nodos %s)", r$Desenlace, r$Sesiones, r$nodos),
                             "", N = r$N, est = r$RP, li = r$li, ls = r$ls, fuente = "Figura 3; 07_A3_dosis.csv") }
# --- Justificación de excluir "VAGINAL DISTOCICO"
TX1 <- aud$TX; t7b <- aud$R$t7b
C[[length(C) + 1]] <- bind_rows(
  fila("11. Vaginal distócico", "Concordancia distócico ~ trauma perineal (desgarro o episiotomía), partos vaginales", "P0 vaginales", est_txt = sub("\\.", ",", sprintf("%.1f %%", 100 * TX1$vd_conc)), fuente = "AUDITORIA §7; AUDITORIA_TABLAS_FASE1.rds"),
  fila("11. Vaginal distócico", "Sensibilidad (trauma → distócico)", "P0 vaginales", est_txt = sub("\\.", ",", sprintf("%.1f %%", 100 * TX1$vd_sens)), fuente = "AUDITORIA §7"),
  fila("11. Vaginal distócico", "VPP (distócico → trauma)", "P0 vaginales", est_txt = sub("\\.", ",", sprintf("%.1f %%", 100 * TX1$vd_ppv)), fuente = "AUDITORIA §7"),
  bind_rows(lapply(seq_len(nrow(t7b)), function(j) fila("11. Vaginal distócico",
    sprintf("Año %s: trauma en distócico %s %% / en eutócico %s %%", t7b$Año[j], t7b$`Trauma perineal en distócico (%)`[j], t7b$`Trauma perineal en eutócico (%)`[j]),
    "P0 vaginales", fuente = "AUDITORIA Tabla 7b"))))
CIF <- bind_rows(C) |> mutate(id = row_number(), .before = 1)
write_excel_csv2(CIF, "productos/resultados.csv")

# =============================================================================
# CONTROL DE CALIDAD
# =============================================================================
qc <- list()
chk <- function(desc, esperado, observado, fuente) qc[[length(qc) + 1]] <<-
  tibble(control = desc, esperado = as.character(esperado), observado = as.character(observado),
         coincide = identical(as.character(esperado), as.character(observado)), fuente)
# (a) Desenlaces: recomputar desde el CSV publicado
r4csv <- csvp("04_resultados_modelos.csv") |> filter(!Desenlace %in% EXCL_DESENLACES)
for (i in seq_len(nrow(r4csv))) { r <- r4csv[i, ]
  x <- CIF |> filter(seccion == "3. Desenlaces", startsWith(indicador, paste0(r$Desenlace, " — RP ajustada")))
  chk(paste(r$Desenlace, "RP aj"), d2(r$RP_aj), x$estimacion, "04_resultados_modelos.csv")
  chk(paste(r$Desenlace, "RP aj IC"), paste(d2(r$RP_aj_li), d2(r$RP_aj_ls)), paste(x$IC_inf, x$IC_sup), "04_resultados_modelos.csv")
  x <- CIF |> filter(indicador == paste(r$Desenlace, "— DR ajustada por 100"))
  chk(paste(r$Desenlace, "DR"), d1(r$DR_aj), x$estimacion, "04_resultados_modelos.csv")
  x <- CIF |> filter(indicador == paste(r$Desenlace, "— eventos/riesgo, PSICO = SI"))
  chk(paste(r$Desenlace, "n/N SI"), paste(fmtn(r$n_si), fmtn(r$N_si)), paste(x$n, x$N), "04_resultados_modelos.csv")
}
# (b) Sensibilidad, Bayes, valor E: desde sus CSV
s5 <- csvp("05_sensibilidad.csv")
for (i in seq_len(nrow(s5))) { r <- s5[i, ]
  x <- CIF |> filter(indicador == paste(r$Desenlace, "—", r$Escenario, "— RP ajustada"))
  chk(paste(r$Desenlace, r$Escenario), paste(d2(r$RP_aj), d2(r$RP_aj_li), d2(r$RP_aj_ls)), paste(x$estimacion, x$IC_inf, x$IC_sup), "05_sensibilidad.csv") }
b5 <- csvp("05_bayes.csv")
chk("Bayes RP", d2(b5$RP_mediana), CIF$estimacion[CIF$indicador == "RP posterior (mediana, CrI 95 %)"], "05_bayes.csv")
chk("Bayes P(RP<0,90)", f_prob(b5$P_RP_lt_090), CIF$estimacion[CIF$indicador == "P(RP < 0,90)"], "05_bayes.csv")
e5 <- csvp("05_evalues.csv")
for (i in seq_len(nrow(e5))) chk(paste("Valor E", e5$Desenlace[i]), d2(e5$E_punto[i]),
  CIF$estimacion[CIF$indicador == paste(e5$Desenlace[i], "— valor E (estimación)")], "05_evalues.csv")
# (c) Flujo y A1/A3 desde CSV
for (i in which(!is.na(flujo$N))) chk(paste("Flujo", flujo$Paso[i]), fmtn(flujo$N[i]), CIF$N[CIF$indicador == flujo$Paso[i]], "fase2_csv/flujo.csv")
a1 <- csvp("03_A1_via_parto.csv")
for (i in seq_len(nrow(a1))) chk(paste("A1", a1$Desenlace[i], a1$Via[i], a1$PSICO[i]), paste(fmtn(a1$n[i]), fmtn(a1$N[i])),
  with(CIF[CIF$indicador == sprintf("%s — vía %s — PSICO = %s", a1$Desenlace[i], a1$Via[i], a1$PSICO[i]), ], paste(n, N)), "03_A1_via_parto.csv")
a3 <- csvp("04_dosis_curvas.csv") |> filter(SESIONES > 0)
for (i in seq_len(nrow(a3))) chk(paste("A3", a3$Desenlace[i], a3$SESIONES[i]), d2(a3$RP[i]),
  CIF$estimacion[CIF$seccion == "10. A3 dosis (exploratorio)" & startsWith(CIF$indicador, sprintf("%s — %s sesiones", a3$Desenlace[i], ifelse(a3$SESIONES[i] == 6, "6+", a3$SESIONES[i])))], "04_dosis_curvas.csv")
# (d) Basales: n (%) frente a la Tabla 1 de tableone
t1 <- csvp("03_tabla1_P0.csv")
for (v in c("Instrucción", "Estado civil", "Afiliación", "Grupo cultural", "Año del parto")) {
  tv <- t1 |> filter(Variable == v)
  for (j in seq_len(nrow(tv))) for (k in c("SI", "NO")) {
    x <- CIF |> filter(indicador == paste0(v, ": ", tv$Nivel[j]), poblacion == paste("P0, PSICO =", k))
    chk(paste("Tabla 1", v, tv$Nivel[j], k), fmt_cell(tv[[k]][j]), sprintf("%s (%s)", x$n, x$`%`), "Tabla 1; 03_tabla1_P0.csv") }
}
# (e) Cifras presentes en los DOCX finales
txt_doc <- function(f) paste(officer::docx_summary(officer::read_docx(f))$text, collapse = " ")
TF <- txt_doc("productos/TABLAS_FIGURAS.docx"); SU <- txt_doc("productos/SUPLEMENTO.docx")
for (i in seq_len(nrow(r4csv))) { r <- r4csv[i, ]
  chk(paste("Tabla 2 DOCX", r$Desenlace), TRUE, grepl(ic(r$RP_aj, r$RP_aj_li, r$RP_aj_ls), TF, fixed = TRUE), "TABLAS_FIGURAS.docx") }
t1f <- csvp("06_tabla1.csv")
chk("Tabla 1 sin comas en rótulos", 0L, sum(grepl(",", t1f$Variable)), "06_tabla1.csv")
chk("Reanimación ausente de Tabla 2 (DOCX)", FALSE, grepl("Reanimación neonatal", sub("Nota: Reanimación.*", "", TF)), "TABLAS_FIGURAS.docx")
tip <- csvp("05_tipping_umbral.csv")[1, ]
chk("S6 Δ IC (rejilla) en S1c DOCX", TRUE, grepl(d1(100 * tip$Delta_IC_incluye_1), SU, fixed = TRUE), "SUPLEMENTO.docx")
chk("S6 Δ RP (rejilla) en S1c DOCX", TRUE, grepl(d1(100 * tip$Delta_RP_cruza_1), SU, fixed = TRUE), "SUPLEMENTO.docx")
chk("Sin rejilla hipotética en SUPLEMENTO", FALSE, grepl("hipotética", SU), "SUPLEMENTO.docx")
for (i in seq_len(nrow(a1))) chk(paste("Tabla S5 DOCX", a1$Desenlace[i], a1$Via[i], a1$PSICO[i]), TRUE,
  grepl(npct(a1$n[i], a1$N[i]), SU, fixed = TRUE), "SUPLEMENTO.docx")
for (i in seq_len(nrow(s5))) chk(paste("Tabla S1a DOCX", s5$Desenlace[i], s5$Escenario[i]), TRUE,
  grepl(ic(s5$RP_aj[i], s5$RP_aj_li[i], s5$RP_aj_ls[i]), SU, fixed = TRUE), "SUPLEMENTO.docx")
# (g) Regla de formato: sin punto decimal en CIFRAS; decimales por tipo
nd <- function(x) ifelse(grepl(",", x), nchar(sub("^.*,", "", x)), 0L)
chk("CIFRAS sin punto decimal", 0L, sum(grepl("\\d\\.\\d{1,2}$|\\d\\.\\d{1,2}[^0-9]", CIF$estimacion) & !grepl("\\d\\.\\d{3}", CIF$estimacion)), "resultados.csv")
chk("RP/IC con 2 decimales", 0L, sum(grepl("RP|valor E", CIF$indicador) & !grepl("DR|Δ", CIF$indicador) & CIF$estimacion != "" & nd(CIF$estimacion) != 2), "resultados.csv")
chk("DR con 1 decimal", 0L, sum(grepl("DR", CIF$indicador) & CIF$estimacion != "" & nd(CIF$estimacion) != 1), "resultados.csv")
chk("% con 1 decimal", 0L, sum(CIF$`%` != "" & nd(CIF$`%`) != 1), "resultados.csv")
QC <- bind_rows(qc)
write_excel_csv(QC, file.path(DIR_CSV, "07_QC_discrepancias.csv"))
n_disc <- sum(!QC$coincide)

# (f) Nombre de la institución: no debe quedar el acrónimo ni el nombre anteriores
patron <- paste0("HG", "OIA|Isidro", " Ayora")   # construido para no contener el literal
busca <- function(files, lector) sapply(files, function(f) sum(grepl(patron, lector(f), ignore.case = TRUE)))
docx_txt <- function(f) { tmp <- tempfile(); unzip(f, exdir = tmp); unlist(lapply(list.files(tmp, "\\.xml$", recursive = TRUE, full.names = TRUE), readLines, warn = FALSE)) }
GREP <- bind_rows(
  tibble(archivo = list.files("scripts", "\\.R$", full.names = TRUE)) |> mutate(coincidencias = busca(archivo, readLines)),
  tibble(archivo = list.files("productos", "\\.docx$", full.names = TRUE)) |> mutate(coincidencias = busca(archivo, docx_txt)),
  tibble(archivo = list.files("productos", "\\.csv$", recursive = TRUE, full.names = TRUE)) |> mutate(coincidencias = busca(archivo, function(f) readLines(f, warn = FALSE))),
  tibble(archivo = list.files(".", recursive = TRUE)) |> filter(grepl(patron, archivo, ignore.case = TRUE)) |> mutate(coincidencias = 1L))
write_excel_csv(GREP, file.path(DIR_CSV, "07_QC_busqueda_institucion.csv"))
n_grep <- sum(GREP$coincidencias)

md5_fin <- tools::md5sum(c(F_ANA, F_MAE))
MD5 <- tibble(archivo = c(F_ANA, F_MAE), md5_antes = unname(md5_ini), md5_despues = unname(md5_fin),
              identico = md5_antes == md5_despues)
write_excel_csv(MD5, file.path(DIR_CSV, "07_QC_md5.csv"))
stopifnot(all(MD5$identico))

# =============================================================================
# FICHA DE MÉTODOS
# =============================================================================
pv <- function(p) tryCatch(as.character(packageVersion(p)), error = function(e) "[no instalado]")
PKG <- c("dplyr", "tidyr", "readr", "stringr", "ggplot2", "patchwork", "officer", "flextable", "tableone",
         "sandwich", "marginaleffects", "rms", "Hmisc", "dagitty", "EValue", "brms", "cmdstanr", "posterior", "bayesplot")
cmdstan_v <- tryCatch(as.character(cmdstanr::cmdstan_version()), error = function(e) "[FALTA]")
src_col <- c(CESAREA = "TIPO_PARTO_VALIDADO", EPISIOTOMIA = "EPISIOTOMIA_VALIDADA", HEMORRAGIA = "HEMORRAGIA_VALIDADA",
             APEGO_PRECOZ = "APEGO_PRECOZ_VALIDADO", OASIS = "DESGARRO_VALIDADO", DESGARRO_CUALQUIERA = "DESGARRO_VALIDADO",
             POSICION_NO_SUPINA = "POSICION_PARTO_VALIDADA", ACOMPANAMIENTO = "ACOMPANAMIENTO_VALIDADO",
             LACTANCIA_1H = "LACTANCIA_VALIDADA", PINZAMIENTO_OPORTUNO = "PINZAMIENTO_OPORTUNO_VALIDADO",
             REANIMACION = "REANIMACION_VALIDADA", APGAR5_MENOR7 = "APGAR_2_RN1", UCI_MATERNA = "A DONDE PASA")
cats <- function(v) { x <- a[[v]]
  if (is.numeric(x)) return(sprintf("numérica, rango %s–%s; NA %s", min(x, na.rm = TRUE), max(x, na.rm = TRUE), fmtn(sum(is.na(x)))))
  t <- sort(table(x, useNA = "ifany"), decreasing = TRUE); paste(sprintf("%s: %s", ifelse(is.na(names(t)), "NA", names(t)), fmtn(t)), collapse = "; ") }
OUTC <- est |> filter(var != "REANIMACION") |> rowwise() |> mutate(
  `Variable fuente` = src_col[var], `Categorías originales (P0, n)` = cats(src_col[var]),
  `Recodificación` = defs$Definición[match(ifelse(var %in% c("LACTANCIA_1H", "PINZAMIENTO_OPORTUNO", "REANIMACION"),
                                                  "LACTANCIA_1H / PINZAMIENTO_OPORTUNO / REANIMACION", var), defs$Variable)],
  Denominador = estm$Denominador[estm$Variable == var],
  `Faltante n (%)` = { pp <- dat[[pob]] & (var != "APGAR5_MENOR7" | !(dat$ANIO %in% 2021)); sprintf("%s (%s %%)", fmtn(sum(is.na(dat[[var]][pp]))), pct(mean(is.na(dat[[var]][pp])))) },
  `Población` = pob) |> ungroup() |>
  select(Jerarquía, Desenlace, `Variable fuente`, `Categorías originales (P0, n)`, `Recodificación`, Denominador, `Población`, `Faltante n (%)`)
COV <- tibble(Covariable = c("Edad al parto (EDAD_FINAL)", "Instrucción", "Estado civil", "Afiliación", "Grupo cultural", "Año", "Cesárea previa"),
  `Variable fuente` = c("EDAD_VALIDADA y año de FECHA_PARTO", "INSTRUCCION", "ESTADO CIVIL", "AFILIACION", "GRUPO CULTURAL", "FECHA NACIMIENTO > FECHA EVENTO > FECHA DE EGRESO", "CIE 10...12/14/66/68"),
  `Recodificación` = c("EDAD_ALT = EDAD_VALIDADA − (2024 − año del parto); < 10 o > 55 → NA",
                       paste(levels(dat$INSTRUCCION), collapse = " / "), paste(levels(dat$ESTADO_CIVIL), collapse = " / "),
                       paste(levels(dat$AFILIACION), collapse = " / "), paste(levels(dat$GRUPO_CULTURAL), collapse = " / "),
                       "2018–2023 categórico (OASIS: 3 categorías)", "O34.2 u O75.7 en cualquier campo"),
  `Faltante en P0 n (%)` = sapply(list(dat$EDAD_FINAL, dat$INSTRUCCION, dat$ESTADO_CIVIL, dat$AFILIACION, dat$GRUPO_CULTURAL, dat$ANIO, dat$CESAREA_PREVIA),
                                  function(x) sprintf("%s (%s %%)", fmtn(sum(is.na(x))), pct(mean(is.na(x))))))
conc_edad <- mean(abs(dat$EDAD_AL_PARTO - dat$EDAD_ALT) <= 1, na.rm = TRUE)
ses_tab <- table(factor(as.integer(a$SESIONES), levels = 0:9))
fl <- function(p) flujo |> filter(grepl(p, Paso))

F <- nuevo_doc()
F$doc <- body_add_par(F$doc, "Ficha de Métodos — Psicoprofilaxis obstétrica, Hospital General Docente de Calderón (HGDC), 2018–2023", style = "heading 1")
F$P("Hechos verificables extraídos de los scripts (scripts/01–07) y de las bases. No es texto del manuscrito. [FALTA] = dato que no consta en los datos ni en los scripts.")
F$H1("Ética (texto literal)")
F$P("The study was approved by the Research Ethics Committee for Human Subjects at the Hospital General Docente de Calderón (CEISH-HGDC-2024-007). Due to its retrospective design based on institutional records, a waiver of informed consent was granted, and data were managed according to confidentiality requirements established in the ethical approval.")
F$H1("Fuente de datos")
F$Bl(sprintf("Archivo crudo en el proyecto: '%s' (%s filas leídas con readr). Bases de trabajo: %s (maestra, N = %s) y %s (analítica, N = %s).", F_RAW, fmtn(raw_n), basename(F_MAE), fmtn(nrow(m)), basename(F_ANA), fmtn(nrow(a))))
F$Bl("Sistema de registro de origen: [FALTA]. Proceso y script de limpieza que generaron bases_limpias/ desde el CSV crudo: [FALTA] (no están en el proyecto; la diferencia entre 23.617 filas leídas del CSV y 23.621 de la maestra no es verificable).")
F$Bl("Período: eventos con año del parto 2018–2023 (año desde FECHA NACIMIENTO del RN > FECHA EVENTO > FECHA DE EGRESO).")
F$Bl(sprintf("Integridad: MD5 de las bases fuente idéntico antes y después de cada script (analítica %s; maestra %s).", md5_fin[[1]], md5_fin[[2]]))
F$H1("Diseño y unidad de análisis")
F$Bl("Cohorte retrospectiva; unidad = evento obstétrico (una fila por parto o cesárea, con datos del RN en columnas). No hay identificador materno ni de historia clínica.")
F$Bl(sprintf("Gemelares/múltiples (TIPO_NACIMIENTO_VALIDADO = GEMELAR o MULTIPLE): n = %s, excluidos del análisis principal (datos del RN2 incompletos: peso del RN2 en %s). Tipo de nacimiento no registrado: n = %s, excluidos del principal e incluidos en la sensibilidad S10.",
  fmtn(aud$TX$n_gem), fmtn(aud$TX$n_gem_peso2), fmtn(aud$TX$n_tn_ambig)))
F$Bl(sprintf("Pseudo-ID materno (fecha de nacimiento materna + lugar) descartado: %s pares observados frente a ≈ %s esperados por azar; además, la codificación del lugar cambió en 2020. Se asume independencia entre eventos (limitación).",
  fmtn(aud$TX$pares_obs), fmtn(aud$TX$pares_esperados_azar)))
F$H1("Poblaciones")
for (p in c("^P0", "^P1 ", "^P1T", "^P2", "^PV", "^PN")) { r <- fl(p); F$Bl(sprintf("%s: N = %s; %s.", r$Paso, fmtn(r$N), r$`Exposición (SI/NO)`)) }
F$Bl("Criterios: P0 = base analítica; P1 = TIPO_NACIMIENTO_VALIDADO = UNICO; P1T = P1 con EG_VALIDADA ≥ 37; P2 = P1T sin cesárea previa; PV = P1T con parto vaginal (eutócico, distócico o vaginal); PN = P1T con NACIDO_VIVO_VALIDADO = SI. Pretérmino (< 37 semanas): solo descriptivo.")
F$Bl(sprintf("Exclusiones maestra → analítica: %s por aborto/legrado (EXCLUIR_ABORTO) y %s con PSICO_VALIDADA = NA.", fmtn(sum(m$EXCLUIR_ABORTO)), fmtn(sum(is.na(m$PSICO_VALIDADA) & !m$EXCLUIR_ABORTO))))
F$H1("Exposición")
F$Bl("Variable: PSICO_VALIDADA (SI/NO); verificado que SESIONES == 0 ⇔ PSICO_VALIDADA = NO en el 100 % de las filas. Secundaria: SESIONES (0–9) → SESIONES_CAT 0, 1, 2, 3, 4, 5, 6+.")
F$Bl(paste0("Distribución de SESIONES en P0: ", paste(sprintf("%s: %s", names(ses_tab), fmtn(ses_tab)), collapse = "; "),
           sprintf(". Regla 6+: las 7–9 sesiones (n = %s) se recodifican como 6+.", fmtn(sum(ses_tab[c("7", "8", "9")])))))
F$Bl(sprintf("No existe fecha ni EG de las sesiones; la temporalidad no es verificable. PSICO = SI con 0 controles prenatales: n = %s (excluidas en S1).", fmtn(aud$TX$si_0ctrl)))
F$H1("Desenlaces")
F$TB(OUTC, "Desenlaces: variable fuente, categorías originales, recodificación, denominador, población y faltantes", 6)
F$Bl(NOTA_REANIM, " Variable fuente: REANIMACION_VALIDADA; se conserva en los CSV de modelos (04) pero no en las tablas de resultados.")
F$Bl(sprintf("'VAGINAL DISTOCICO' excluido como desenlace: en los partos vaginales coincide con trauma perineal (desgarro I–IV o episiotomía); concordancia %s %%, sensibilidad %s %%, VPP %s %%. Codificación inconsistente en 2020–2021 (trauma en distócico %s %% y %s %%, frente a ≥ 99 %% en los demás años; trauma en eutócico %s %% y %s %%).",
  pct(aud$TX$vd_conc), pct(aud$TX$vd_sens), pct(aud$TX$vd_ppv),
  t7b$`Trauma perineal en distócico (%)`[t7b$Año == 2020], t7b$`Trauma perineal en distócico (%)`[t7b$Año == 2021],
  t7b$`Trauma perineal en eutócico (%)`[t7b$Año == 2020], t7b$`Trauma perineal en eutócico (%)`[t7b$Año == 2021]))
F$Bl("Episiotomía en cesárea = no aplicable (en origen figuraba 'NO'). Apgar: 2021 excluido (faltante estructural ≈ 100 %), sin imputación.")
F$H1("Covariables")
F$TB(COV, "Covariables: fuente, recodificación y faltantes en P0", 7)
F$Bl("Regla de agrupación: categorías definidas por criterio clínico; fusión con el par clínico preespecificado si la categoría tiene < 5 % de P0 o < 10 eventos en el desenlace. Aplicaciones en P0:")
for (i in seq_len(nrow(regla))) F$Bl(sprintf("  %s: '%s' (%s %%) → %s.", regla$Variable[i], regla$`Categoría < 5 %`[i], pct(regla$`Proporción en P0`[i]), regla$`Fusionada en`[i]))
F$Bl(sprintf("Edad: EDAD_VALIDADA corresponde a la edad en una fecha de extracción (~31/12/2024), no al parto. Se definió EDAD_ALT = EDAD_VALIDADA − (2024 − año del parto). Concordancia ±1 año con la edad calculada desde FECHA NACIMI. MADRE: %s %% (< 95 %% → regla preespecificada: usar EDAD_ALT). Error de construcción ±1 año.", pct(conc_edad)))
F$H1("Decisiones analíticas y su justificación")
F$Bl("Restricción a ≥ 37 semanas en todas las poblaciones principales, para mitigar el sesgo de tiempo inmortal (menos sesiones en partos más tempranos). La EG al parto no se ajusta: es consecuencia del momento del parto y su ajuste puede sesgar las asociaciones (Wilcox AJ, Weinberg CR, Basso O. Am J Epidemiol 2011;174:1062–8. doi:10.1093/aje/kwr230). La restricción equivale a condicionar en la EG; abre caminos de selección declarados en los DAG.")
F$Bl("No se ajusta por RIESGO/SCORE al ingreso (registrados después de la exposición; colisionador con la comorbilidad en el DAG) ni por controles prenatales (efecto neto incierto en el DAG; solo en S3). Tampoco por mediadores (acompañamiento, anestesia, posición, vía del parto, manejo activo).")
F$Bl("Cesárea previa = O34.2 u O75.7 en cualquiera de los cuatro campos CIE-10; sensibilidad desconocida. Se excluye en P2 y se ajusta fuera de P2.")
F$Bl("FECHA_PARTO = FECHA NACIMIENTO (RN) > FECHA EVENTO > FECHA DE EGRESO (FECHA EVENTO vacía en el 62 %). Solo se usa el año, porque hay intercambio día/mes en fechas ambiguas.")
F$Bl("Conjuntos de ajuste derivados de DAG (dagitty), sin selección por p-valor ni stepwise. Con paridad, motivación y comorbilidad no medidas, ningún desenlace es identificable.")
F$Bl("Análisis de caso completo (faltante del desenlace < 5 %, salvo hemorragia ≈ 6 % y reanimación ≈ 7 %; ninguno diferencial > 5 puntos entre grupos). Escenarios extremos (S4) para la hemorragia.")
F$H1("Modelos y software")
F$Bl(sprintf("RP: regresión de Poisson con enlace log (stats::glm) y varianza robusta sandwich::vcovHC tipo HC0 (sandwich %s). IC 95 %% de Wald.", pv("sandwich")))
F$Bl(sprintf("DR ajustada: estandarización (G-computation) con marginaleffects::avg_comparisons, vcov = HC0 (marginaleffects %s), por 100 partos.", pv("marginaleffects")))
F$Bl(sprintf("Edad: spline cúbico restringido rms::rcs con 3 nodos en los percentiles por defecto de Hmisc (nodos calculados en cada muestra analítica; rms %s, Hmisc %s). OASIS: edad lineal.", pv("rms"), pv("Hmisc")))
F$Bl(sprintf("Dosis (exploratoria): SESIONES (6+ = 6) con rcs de 3 nodos en %s sesiones; referencia 0 sesiones; mismo ajuste y población que el modelo principal; IC por método delta con varianza HC0 (Tabla A3: productos/csv/07_A3_dosis.csv).", paste(unique(dres$nodos), collapse = " / ")))
F$Bl(sprintf("Bayes (S7, solo primario): brms %s con backend cmdstanr %s (CmdStan %s); verosimilitud Poisson log; prior normal(0; 0,35) sobre log(RP) de PSICO; normal(0; 1) en los demás coeficientes; student_t(3; 0; 2,5) en el intercepto; 4 cadenas, 2000 iteraciones (1000 de calentamiento); semilla 20184. Edad como base rcs centrada y escalada (/10).", pv("brms"), pv("cmdstanr"), cmdstan_v))
F$Bl(sprintf("Valor E: EValue::evalues.RR (EValue %s) para la RP ajustada y el límite del IC más cercano a 1.", pv("EValue")))
F$Bl(sprintf("QBA por nuliparidad (S6, sensibilidad principal): NO se ejecutó Monte Carlo. Por decisión del investigador se usó un tipping-point determinista con el factor de sesgo de un confusor binario, B = [1 + p1(RR − 1)] / [1 + p0(RR − 1)], con p0 = p̄ − w1·Δ y p1 = p0 + Δ, sobre una rejilla Δ (SI − NO) de −40 a +40 puntos en pasos de 0,1, más la raíz exacta (uniroot). Parámetros de Vogel et al. 2015 (doi:10.1016/S2214-109X(15)70094-X; PMID 25866355), Figura 2, paneles A y B, WHOMCS 2010–11, IDH alto/muy alto: tamaño/cesárea G1 24,0/24,8 %%, G2 13,5/54,2 %%, G3 25,0/9,8 %%, G4 8,2/28,7 %% (transcritos por el investigador; no cotejados por el analista). RR (ponderada por tamaño) = %s; nuliparidad = %s.",
  f_rp(r05$vogel_derivados$valor[3]), paste(f_pct(r05$vogel_derivados$valor[4]), "%")))
F$Bl(sprintf("Tabla 1: tableone %s (SMD). DAG: dagitty %s. Figuras: ggplot2 %s (PNG 600 dpi y TIFF LZW). Documentos: officer %s y flextable %s.", pv("tableone"), pv("dagitty"), pv("ggplot2"), pv("officer"), pv("flextable")))
F$Bl(sprintf("R %s (%s). sessionInfo completo: productos/sessionInfo_0*.txt.", paste(R.version$major, R.version$minor, sep = "."), R.version$platform))
F$TB(tibble(Paquete = PKG, Versión = sapply(PKG, pv)), "Versiones de los paquetes", 7)
F$H1("Lista [FALTA] para el investigador")
for (x in c("Norma del MSP del programa de psicoprofilaxis: contenido, número de sesiones, semana de inicio y quién lo imparte.",
            "Definición institucional de hemorragia posparto (umbral y método de estimación de la pérdida).",
            "Definiciones institucionales del grado de desgarro, la reanimación neonatal y el apego precoz.",
            "Descripción del HGDC: nivel de atención y número de partos por año.",
            "Sistema de registro de origen y script de limpieza que generó bases_limpias/.",
            "Cotejo de las cifras de Vogel 2015 (Figura 2) contra el artículo original: transcritas por el investigador, no verificadas por el analista.",
            "Referencias que sustenten cada arista de los DAG (salvo la EG, Wilcox 2011).")) F$Bl("[FALTA] ", x)
print(F$doc, target = "productos/FICHA_METODOS.docx")

# =============================================================================
# DOCX de CIFRAS
# =============================================================================
K <- nuevo_doc()
K$doc <- body_add_par(K$doc, "Cifras de Resultados — Psicoprofilaxis obstétrica, Hospital General Docente de Calderón (HGDC), 2018–2023", style = "heading 1")
K$P("Una fila por cifra, con su fuente (tabla o CSV). Decimales con coma; IC al 95 %; RP con 2 decimales y DR con 1. El mismo contenido está en productos/resultados.csv (separador ';').")
K$H2("Control de calidad")
K$Bl(sprintf("Comprobaciones cruzadas cifra ↔ CSV ↔ DOCX: %s; discrepancias: %s (detalle en productos/csv/07_QC_discrepancias.csv).", fmtn(nrow(QC)), fmtn(n_disc)))
K$Bl(sprintf("Búsqueda del acrónimo y del nombre institucional anteriores en scripts, DOCX, CSV y nombres de archivo: %s coincidencias (07_QC_busqueda_institucion.csv).", fmtn(n_grep)))
K$Bl(sprintf("MD5 de las fuentes antes y después: %s.", ifelse(all(MD5$identico), "idéntico", "DIFERENTE")))
for (sec in unique(CIF$seccion)) {
  K$H2(sec)
  K$TB(CIF |> filter(seccion == sec) |> select(-seccion), sec, 6)
}
print(K$doc, target = "productos/CIFRAS_RESULTADOS.docx")

writeLines(capture.output(sessionInfo()), "productos/sessionInfo_07_paquete_redaccion.txt")
log_cambio(c("- Fase 5: institución corregida a Hospital General Docente de Calderón (HGDC) en scripts, DOCX y figuras; cadena 01→06 regenerada.",
             "- 03: añadida A1 (hemorragia y apego por vía del parto). 06: suplemento S4 (características de P2), S5 (A1), S6 (variación temporal) y S7 (pretérmino).",
             sprintf("- 07_paquete_redaccion.R: FICHA_METODOS.docx, CIFRAS_RESULTADOS.docx, resultados.csv (%d cifras); QC: %d comprobaciones, %d discrepancias; búsqueda del nombre anterior: %d; MD5 idéntico.",
                     nrow(CIF), nrow(QC), n_disc, n_grep)))
cat(sprintf("OK 07 | cifras %d | QC %d | discrepancias %d | grep %d\n", nrow(CIF), nrow(QC), n_disc, n_grep))
if (n_disc > 0) print(QC |> filter(!coincide), n = 50)
