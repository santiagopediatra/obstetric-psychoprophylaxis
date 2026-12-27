# =============================================================================
# 06_tablas_figuras.R — Productos finales (DOCX + CSV; figuras PNG 600 dpi y TIFF)
#  - productos/TABLAS.xlsx : tablas principales y suplementarias
#  - productos/TABLAS_FIGURAS.docx : Fig 1, Tabla 1, Tabla 2, Fig 2, Fig 3
#  - productos/SUPLEMENTO.docx     : S1 sensibilidad, S2 definiciones y denominadores,
#                                    S3 faltantes, Fig S1 DAG, Fig S2 QBA, Fig S3 pp_check
#  - productos/RESUMEN_TECNICO.docx: resumen técnico en español (no es el manuscrito)
# =============================================================================
source("scripts/00_funciones.R")
suppressPackageStartupMessages(library(patchwork))
spec <- readRDS(F_SPEC); est <- spec$est
r03 <- readRDS("bases_derivadas/RESULTADOS_03_DESCRIPTIVOS.rds")
r04 <- readRDS("bases_derivadas/RESULTADOS_04_MODELOS.rds")
r05 <- readRDS("bases_derivadas/RESULTADOS_05_SENSIBILIDAD.rds")
f2  <- "productos/fase2_csv"
CSVF <- list()
POB <- c(P2 = "P2", PV = "PV", P1T = "P1T", PN = "PN")

# ---- Tabla 1 -------------------------------------------------------------------
EST_ES <- c("(mean (SD))" = "media (DE)", "(%)" = "n (%)", "(median [IQR])" = "mediana [RIC]")
T1 <- r03$tabla1_P0 |>
  mutate(Variable = ifelse(Variable == "n", "N", ifelse(Estadistico %in% names(EST_ES),
                                                        paste0(Variable, " — ", EST_ES[Estadistico]), Variable))) |>
  select(Variable, Nivel, Overall, NO, SI, SMD, SMD_num, Missing) |>
  mutate(across(c(Overall, NO, SI, Missing), ~ ifelse(is.na(.x), "", fmt_cell(.x))),
         SMD = ifelse(is.na(SMD_num), "", f_smd(SMD_num))) |>
  select(-SMD_num) |> rename(Total = Overall, `PSICO = NO` = NO, `PSICO = SI` = SI, `Faltante (%)` = Missing) |>
  mutate(Variable = ifelse(duplicated(Variable), "", Variable))
CSVF$tabla1 <- T1

# ---- Tabla S4: características por exposición en P2 ---------------------------
source("scripts/00_tabla1.R")
p2 <- readRDS(F_DAT) |> filter(P2) |> variables_tabla1()
primario <- est |> filter(var == "CESAREA", pob == "P2")
stopifnot("Estimando de cesárea en P2" = nrow(primario) == 1L)
vars_modelo <- c(primario$var, "PSICO", vars_de(spec$AJUSTE[[primario$ajuste]]))
completo <- complete.cases(p2[, vars_modelo])
elegibles <- table(p2$PSICO)
incluidos <- table(p2$PSICO[completo])
stopifnot(
  "P2 elegible: 2.957 + 14.819 = 17.776" =
    nrow(p2) == 17776 && elegibles[["NO"]] == 2957 && elegibles[["SI"]] == 14819,
  "P2 incluido: 2.904 + 14.708 = 17.612" =
    sum(completo) == 17612 && incluidos[["NO"]] == 2904 && incluidos[["SI"]] == 14708
)
s4_base <- tabla1(p2, VARS_TABLA1_P2)
faltantes <- vapply(p2[VARS_TABLA1_P2], function(x) sum(is.na(x)), integer(1))
faltantes_txt <- setNames(sprintf("%s (%s %%)", fmtn(faltantes), pct(faltantes / nrow(p2))),
                         names(faltantes))
S4 <- s4_base |>
  transmute(
    Variable = case_when(
      Variable == "n" ~ "N",
      duplicated(Variable) ~ paste0("    ", Nivel),
      Nivel != "" ~ paste0(Variable, " — ", Nivel, ", ", EST_ES[Estadistico]),
      TRUE ~ paste0(Variable, " — ", EST_ES[Estadistico])
    ),
    `Ninguna sesión registrada` = fmt_cell(NO),
    `≥ 1 sesión registrada` = fmt_cell(SI),
    SMD = ifelse(is.na(SMD_num), "", f_smd(SMD_num)),
    `Faltantes n (%)` = ifelse(s4_base$Variable == "n" | duplicated(s4_base$Variable), "",
                            unname(faltantes_txt[s4_base$Variable]))
  )
inclusion_txt <- function(grupo) {
  sprintf("%s/%s (%s %%)", fmtn(incluidos[[grupo]]), fmtn(elegibles[[grupo]]),
          pct(incluidos[[grupo]] / elegibles[[grupo]]))
}
S4 <- bind_rows(S4, tibble(
  Variable = "Incluidos en el modelo principal, n/N (%)",
  `Ninguna sesión registrada` = inclusion_txt("NO"),
  `≥ 1 sesión registrada` = inclusion_txt("SI"), SMD = "", `Faltantes n (%)` = ""
))
CSVF$S4_caracteristicas_P2 <- S4
s4_top <- s4_base |> filter(!is.na(SMD_num)) |> arrange(desc(abs(SMD_num))) |> slice_head(n = 3)
cat("Mayores |SMD| en P2\n")
print(s4_top |> select(Variable, SMD_num))

# ---- Tabla 2 -------------------------------------------------------------------
res <- r04$res |> filter(!Desenlace %in% EXCL_DESENLACES)
T2 <- res |> mutate(orden = match(Jerarquía, c("Primario", "Secundario 1", "Secundario 2", "Secundario 3", "Exploratorio"))) |>
  arrange(orden) |>
  transmute(Jerarquía, Desenlace, Población,
            `PSICO = SI n/N (%)` = npct(n_si, N_si), `PSICO = NO n/N (%)` = npct(n_no, N_no),
            `RP cruda (IC 95 %)` = ic(RP_cruda, RP_cruda_li, RP_cruda_ls),
            `RP ajustada (IC 95 %)` = ic(RP_aj, RP_aj_li, RP_aj_ls),
            `DR ajustada por 100 (IC 95 %)` = ic(DR_aj, DR_aj_li, DR_aj_ls, 1))
CSVF$tabla2 <- res
# ---- Figura 2: forest ------------------------------------------------------------
fp <- res |> mutate(Jer = ifelse(Jerarquía == "Exploratorio", "Exploratorio", ifelse(Jerarquía == "Primario", "Primario", "Secundario")),
                    Jer = factor(Jer, c("Primario", "Secundario", "Exploratorio")),
                    lab = sprintf("%s (%s)", Desenlace, Población),
                    txt = ic(RP_aj, RP_aj_li, RP_aj_ls)) |>
  arrange(Jer, desc(RP_aj)) |> mutate(lab = factor(lab, rev(unique(lab))))
g2 <- ggplot(fp, aes(RP_aj, lab)) +
  geom_vline(xintercept = 1, linetype = 2, colour = "grey40") +
  geom_errorbar(aes(xmin = RP_aj_li, xmax = RP_aj_ls), width = .25, linewidth = .4, orientation = "y") +
  geom_point(aes(shape = Jer), size = 2, fill = "white") +
  geom_text(aes(x = 2.6, label = txt), hjust = 0, size = 2.4) +
  scale_shape_manual(values = c(Primario = 15, Secundario = 16, Exploratorio = 21), name = NULL) +
  scale_x_log10(breaks = c(0.4, 0.6, 0.8, 1, 1.25, 1.5, 2), labels = function(x) sub(".", ",", x, fixed = TRUE)) +
  coord_cartesian(xlim = c(0.35, 4.2), clip = "off") +
  facet_grid(Jer ~ ., scales = "free_y", space = "free_y") +
  labs(x = "RP ajustada (escala log; IC 95 %)", y = NULL,
       title = "Figura 2. Asociación entre psicoprofilaxis y desenlaces (RP ajustada)",
       caption = "Poisson con varianza robusta (HC0). Partos de feto único ≥ 37 semanas. Exploratorios sin corrección por multiplicidad.") +
  theme_minimal(base_size = 8) + theme(legend.position = "bottom", panel.grid.minor = element_blank(),
                                       strip.text.y = element_text(angle = 0, face = "bold"))
save_fig(g2, "Figura2_forest", 7.5, 5.2)

# ---- Figura 3: dosis-respuesta ----------------------------------------------------
dc <- r04$dosis_curvas |> mutate(Desenlace = factor(Desenlace, unique(Desenlace)))
dh <- r04$dosis_hist |> mutate(Desenlace = factor(Desenlace, levels(dc$Desenlace)))
dres <- r04$dosis_resumen
g3a <- ggplot(dc, aes(SESIONES, RP)) +
  geom_hline(yintercept = 1, linetype = 2, colour = "grey40") +
  geom_ribbon(aes(ymin = li, ymax = ls), fill = "#2B6CB0", alpha = .18) +
  geom_line(colour = "#2B6CB0", linewidth = .7) + geom_point(colour = "#2B6CB0", size = 1.2) +
  facet_wrap(~ Desenlace, nrow = 1, scales = "free_y") +
  scale_x_continuous(breaks = 0:6, labels = c(0:5, "6+")) +
  scale_y_continuous(labels = function(x) sub(".", ",", format(x), fixed = TRUE)) +
  labs(x = NULL, y = "RP frente a 0 sesiones (IC 95 %)",
       title = "Figura 3. Sesiones de psicoprofilaxis y desenlaces (EXPLORATORIO)",
       subtitle = "Spline cúbico restringido (3 nodos en 0, 2 y 6 sesiones), mismo ajuste que el modelo principal; partos ≥ 37 semanas") +
  theme_minimal(base_size = 8) + theme(panel.grid.minor = element_blank())
g3b <- ggplot(dh, aes(SESIONES, n)) + geom_col(fill = "grey65", width = .7) +
  facet_wrap(~ Desenlace, nrow = 1, scales = "free_y") +
  scale_x_continuous(breaks = 0:6, labels = c(0:5, "6+")) +
  labs(x = "Número de sesiones", y = "Mujeres (n)") +
  theme_minimal(base_size = 8) + theme(strip.text = element_blank(), panel.grid.minor = element_blank())
g3 <- g3a / g3b + plot_layout(heights = c(3, 1))
save_fig(g3, "Figura3_dosis", 9, 4.6)
CSVF$figura3_dosis <- r04$dosis_curvas; CSVF$figura2_forest <- fp |> select(-lab, -txt)

# ---- Suplemento S1: sensibilidad ---------------------------------------------------
sens <- r05$sensibilidad
S1 <- sens |> transmute(Jerarquía, Desenlace, Escenario, N = fmtn(N), Eventos = fmtn(eventos),
                        `RP ajustada (IC 95 %)` = ic(RP_aj, RP_aj_li, RP_aj_ls),
                        `DR por 100 (IC 95 %)` = ic(DR_aj, DR_aj_li, DR_aj_ls, 1))
EV <- r05$evalues |> transmute(Jerarquía, Desenlace, `RP ajustada (IC 95 %)` = ic(RP_aj, RP_aj_li, RP_aj_ls),
                               `Valor E (estimación)` = dec(E_punto), `Valor E (límite del IC)` = dec(E_IC))
BY <- r05$bayes
BYt <- tibble(Parámetro = c("N", "Prior log(RP) PSICO", "Priors restantes", "RP posterior, mediana (CrI 95 %)",
                            "P(RP < 0,90)", "P(RP < 1)", "R-hat máximo (todos los parámetros)",
                            "ESS bulk mínimo", "ESS tail mínimo", "Divergencias", "R-hat / ESS bulk / ESS tail (PSICO)"),
              Valor = c(fmtn(BY$N), BY$prior_logRP, BY$prior_otros, ic(BY$RP_mediana, BY$RP_CrI_li, BY$RP_CrI_ls),
                        f_prob(BY$P_RP_lt_090), f_prob(BY$P_RP_lt_1), f_rhat(BY$Rhat_max),
                        fmtn(BY$ESS_bulk_min), fmtn(BY$ESS_tail_min), fmtn(BY$divergencias),
                        sprintf("%s / %s / %s", f_rhat(BY$Rhat_PSICO), fmtn(BY$ESS_bulk_PSICO), fmtn(BY$ESS_tail_PSICO))))
NA_TXT <- "No se alcanza (−40 a +40)"
TIPu <- r05$tipping_umbral |> transmute(`RR nuliparidad→cesárea` = dec(RR_UY, 2), `Nuliparidad global` = paste0(pct(pbar, 1), " %"),
                                        Sentido = sentido,
                                        `Δ: IC incluye 1 (rejilla 0,1)` = ifelse(is.na(Delta_IC_incluye_1), NA_TXT, f_um(100 * Delta_IC_incluye_1)),
                                        `Δ: IC incluye 1 (raíz exacta)` = ifelse(is.na(Delta_IC_exacto), NA_TXT, f_um(100 * Delta_IC_exacto)),
                                        `Δ: RP = 1 (rejilla 0,1)` = ifelse(is.na(Delta_RP_cruza_1), NA_TXT, f_um(100 * Delta_RP_cruza_1)),
                                        `Δ: RP = 1 (raíz exacta)` = ifelse(is.na(Delta_RP_exacto), NA_TXT, f_um(100 * Delta_RP_exacto)))
VPAR <- r05$vogel_derivados
S8 <- r05$S8_menor20 |> transmute(PSICO, `Cesáreas n/N (%)` = npct(n, N), `Eventos totales` = eventos_total, Modelo = modelo)
S9 <- r05$S9_Z356 |> transmute(PSICO, `Cesáreas n/N (%)` = npct(n, N))
PRE <- r03$pretermino |> filter(!Desenlace %in% EXCL_DESENLACES) |> transmute(Jerarquía, Desenlace, `PSICO = SI n/N (%)` = npct(n_si, N_si), `PSICO = NO n/N (%)` = npct(n_no, N_no))
DG <- r04$diag |> filter(!Desenlace %in% EXCL_DESENLACES) |> transmute(Desenlace, N = fmtn(N), Eventos = fmtn(eventos), `Parámetros` = parametros, EPV = dec(EPV, 1),
                            `Convergió` = ifelse(convergio, "Sí", "No"), `Máx. riesgo ajustado` = dec(max_ajustado, 2),
                            `n ajustados > 1` = n_ajustado_gt1, `Regla < 10 eventos` = regla10, `Celdas escasas` = celdas_escasas)
CSVF$S1_sensibilidad <- sens; CSVF$S1_evalues <- r05$evalues; CSVF$S1_bayes <- BY; CSVF$S1_tipping <- r05$tipping
CSVF$S1_tipping_umbral <- r05$tipping_umbral; CSVF$S1_menor20 <- r05$S8_menor20; CSVF$S1_Z356 <- r05$S9_Z356
CSVF$S1_diagnosticos <- r04$diag |> filter(!Desenlace %in% EXCL_DESENLACES)

# ---- Suplemento S2: definiciones y denominadores --------------------------------------
defs <- read_csv(file.path(f2, "definiciones.csv"), show_col_types = FALSE)
estm <- read_csv(file.path(f2, "estimandos.csv"), show_col_types = FALSE)
flujo <- read_csv(file.path(f2, "flujo.csv"), show_col_types = FALSE)
S2 <- estm |> filter(!Desenlace %in% EXCL_DESENLACES) |> transmute(Jerarquía, Desenlace, Población, Denominador, Estimando = Tipo, Ajuste,
                        `N población` = fmtn(N_pob), `N analizable` = fmtn(N_analizable), Eventos = fmtn(Eventos), EPV = dec(EPV, 1))
CSVF$S2_definiciones <- defs; CSVF$S2_denominadores <- estm |> filter(!Desenlace %in% EXCL_DESENLACES); CSVF$S2_flujo <- flujo
# ---- Suplemento S3: faltantes ------------------------------------------------------------
S3 <- r03$faltantes |> filter(!Desenlace %in% EXCL_DESENLACES) |> mutate(across(c(SI, NO), ~ pct(.x)), dif_puntos = dec(dif_puntos, 1),
                              diferencial = ifelse(diferencial, "SÍ (> 5 puntos)", "No")) |>
  rename(`Faltante SI (%)` = SI, `Faltante NO (%)` = NO, `Diferencia (puntos)` = dif_puntos, `Diferencial` = diferencial)
S3_tot <- S3 |> filter(Año == "Total") |> select(-Año)
S3_anio_flag <- S3 |> filter(Año != "Total", Diferencial != "No")
CSVF$S3_faltantes <- r03$faltantes |> filter(!Desenlace %in% EXCL_DESENLACES)
source("scripts/06_variacion_temporal.R")

# ---- Suplemento S5 (A1) y S7 (A2) ---------------------------------------------------
A1 <- r03$A1_via_parto |> mutate(txt = npct(n, N)) |> select(Desenlace, Población, Vía = Via, PSICO, txt) |>
  pivot_wider(names_from = PSICO, values_from = txt) |> rename(`PSICO = SI n/N (%)` = SI, `PSICO = NO n/N (%)` = NO)
CSVF$S5_via_parto <- r03$A1_via_parto; CSVF$S7_pretermino <- r03$pretermino |> filter(!Desenlace %in% EXCL_DESENLACES)
ABR <- "Abreviaturas: PSICO, psicoprofilaxis obstétrica (≥ 1 sesión); RP, razón de prevalencias; DR, diferencia de riesgos; IC, intervalo de confianza; EG, edad gestacional; OASIS, desgarro perineal de grado III–IV; RN, recién nacido; SMD, diferencia estandarizada de medias; HGDC, Hospital General Docente de Calderón."
NOTA_MOD <- "Modelo: regresión de Poisson con enlace log y varianza robusta (HC0); DR por estandarización (marginaleffects). Ajuste: P2 = edad (spline cúbico restringido, 3 nodos), instrucción, estado civil, afiliación, grupo cultural y año; P1T, PV y PN = el mismo + cesárea previa (O34.2/O75.7); OASIS = edad lineal, instrucción, año (3 categorías) y cesárea previa."
NOTA_POB <- "Poblaciones (feto único ≥ 37 semanas, HGDC 2018–2023): P1T, todas (hemorragia, acompañamiento, UCI); P2, P1T sin cesárea previa (cesárea); PV, partos vaginales de P1T (estimandos condicionales a la vía); PN, recién nacidos vivos de P1T (neonatales; Apgar sin 2021)."

hojas <- list(
  `Tabla 1` = T1, `Tabla 2` = T2, `Tabla S1a` = S1, `Tabla S1b` = EV,
  `Tabla S1c` = TIPu, `Tabla S1d` = BYt, `Tabla S1e` = S8, `Tabla S1f` = S9,
  `Tabla S1h` = DG, `Tabla S2a` = defs, `Tabla S2b` = S2, `Tabla S3a` = S3_tot
)
if (nrow(S3_anio_flag)) hojas[["Tabla S3b"]] <- S3_anio_flag |> select(-Diferencial)
hojas <- c(hojas, list(`Tabla S4` = S4, `Tabla S5` = A1, `Tabla S6` = S6_anual, `Tabla S7` = PRE))
libro <- openxlsx::createWorkbook()
for (nombre in names(hojas)) {
  openxlsx::addWorksheet(libro, nombre)
  if (nombre != "Tabla S6") {
    openxlsx::writeData(libro, nombre, hojas[[nombre]])
    openxlsx::freezePane(libro, nombre, firstRow = TRUE)
  }
}
openxlsx::setColWidths(libro, "Tabla S4", cols = 1:5, widths = c(62, 25, 25, 11, 20))
ajuste_celda <- openxlsx::createStyle(wrapText = TRUE, valign = "center")
openxlsx::addStyle(libro, "Tabla S4", ajuste_celda, rows = seq_len(nrow(S4) + 1L),
                   cols = 1:5, gridExpand = TRUE)
openxlsx::setRowHeights(libro, "Tabla S4", rows = seq_len(nrow(S4) + 1L), heights = 25)
openxlsx::freezePane(libro, "Tabla S6", firstActiveRow = 4)
openxlsx::writeData(libro, "Tabla S6", "Variación temporal de P2 (exploratorio, no preespecificado)")
openxlsx::writeData(libro, "Tabla S6", S6_anual, startRow = 3)
openxlsx::writeData(libro, "Tabla S6", S6_rp, startRow = nrow(S6_anual) + 6)
openxlsx::writeData(libro, "Tabla S6", S6_wald, startRow = nrow(S6_anual) + nrow(S6_rp) + 9)
fila_nota <- nrow(S6_anual) + nrow(S6_rp) + 13
openxlsx::mergeCells(libro, "Tabla S6", cols = 1:6, rows = fila_nota)
openxlsx::writeData(libro, "Tabla S6", nota_s6, startRow = fila_nota)
openxlsx::addStyle(libro, "Tabla S6", ajuste_celda, rows = fila_nota, cols = 1)
openxlsx::setRowHeights(libro, "Tabla S6", rows = fila_nota, heights = 45)
openxlsx::setColWidths(libro, "Tabla S6", cols = 1:6, widths = c(41, 22, 28, 22, 25, 27))
openxlsx::saveWorkbook(libro, "productos/TABLAS.xlsx", overwrite = TRUE)
for (k in names(CSVF)) write_excel_csv(CSVF[[k]], file.path(DIR_CSV, paste0("06_", k, ".csv")))

# =============================================================================
# DOCX 1: TABLAS Y FIGURAS
# =============================================================================
D <- nuevo_doc()
D$doc <- body_add_par(D$doc, "Tablas y figuras — Psicoprofilaxis obstétrica y desenlaces maternos y neonatales, Hospital General Docente de Calderón (HGDC) 2018–2023", style = "heading 1")
D$P("Generado por scripts/06_tablas_figuras.R el ", format(Sys.Date(), "%d/%m/%Y"), ". Cifras en productos/csv/06_*.csv.")
D$H2("Figura 1. Diagrama de flujo")
D$IMG(file.path(DIR_FIG, "Figura1_flujo.png"), 6.5, 5.36)
D$P("Figura 1. Diagrama de flujo de la cohorte de eventos obstétricos del Hospital General Docente de Calderón (HGDC), 2018–2023: N y motivo de cada exclusión, y poblaciones de análisis (P0, P1, P1T, P2, PV, PN) con su distribución por exposición (SI/NO). ", ABR)
D$H2("Tabla 1. Características por exposición (P0, cohorte total)")
D$TB(T1, sprintf("Tabla 1. Características basales por exposición a psicoprofilaxis en la cohorte total (P0; N = %s), HGDC 2018–2023. Media (DE), mediana [RIC] o n (%%); SMD = diferencia estandarizada de medias (|SMD| > 0,10 indica desequilibrio).", fmtn(flujo$N[grepl("^P0", flujo$Paso)])), 7)
D$P(ABR, " Nota: la edad es EDAD_ALT = EDAD_VALIDADA − (2024 − año del parto), con un error de construcción de ±1 año. La cesárea previa se identifica por O34.2/O75.7 (sensibilidad desconocida).")
D$H2("Tabla 2. Desenlaces por jerarquía")
D$TB(T2, "Tabla 2. Psicoprofilaxis (≥ 1 sesión frente a 0) y desenlaces maternos y neonatales por jerarquía, partos de feto único ≥ 37 semanas, HGDC 2018–2023. n/N (%), RP cruda y ajustada (IC 95 %) y DR ajustada por 100 partos (IC 95 %); análisis de caso completo.", 6.5)
D$P(NOTA_POB, " ", NOTA_MOD, " Los exploratorios no tienen corrección por multiplicidad. ", ABR)
D$H2("Figura 2. Forest plot")
D$IMG(file.path(DIR_FIG, "Figura2_forest.png"), 6.5, 4.5)
D$P("Figura 2. RP ajustada (IC 95 %, escala logarítmica) de cada desenlace para psicoprofilaxis (≥ 1 sesión) frente a ninguna sesión, por jerarquía. ", NOTA_POB, " ", NOTA_MOD, " ", ABR)
D$H2("Figura 3. Dosis-respuesta (exploratorio)")
D$IMG(file.path(DIR_FIG, "Figura3_dosis.png"), 6.5, 3.32)
D$P("Figura 3 (exploratoria). RP (IC 95 %) según el número de sesiones (0 a 6+; 7–9 recodificadas como 6+) frente a 0 sesiones, para el primario y los secundarios. Spline cúbico restringido con 3 nodos (0, 2 y 6 sesiones), con el mismo ajuste y la misma población que el modelo principal de cada desenlace; abajo, la distribución de mujeres por número de sesiones. ", NOTA_POB, " ", ABR)
D$P("Pruebas de Wald (varianza robusta) para la spline de sesiones; se informan solo como descripción de la forma de la curva: ",
    paste(sprintf("%s: global p %s; no linealidad p %s", dres$Desenlace, f_p(dres$p_global), f_p(dres$p_nolineal)), collapse = "; "), ".")
print(D$doc, target = "productos/TABLAS_FIGURAS.docx")

# =============================================================================
# DOCX 2: SUPLEMENTO
# =============================================================================
S <- nuevo_doc()
S$doc <- body_add_par(S$doc, "Material suplementario", style = "heading 1")
S$H1("S1. Análisis de sensibilidad")
S$TB(S1, "Tabla S1a. Análisis de sensibilidad: RP ajustada y DR (IC 95 %) del primario (cesárea, P2), los secundarios (episiotomía, PV; hemorragia, P1T; apego precoz, PN) y OASIS (exploratorio, PV), HGDC 2018–2023", 6.5)
S$P("S1: excluye PSICO = SI con 0 controles; S2: excluye 7–9 sesiones y banderas de plausibilidad; S3: añade controles prenatales (spline, 3 nodos); S4: escenarios extremos de faltantes (desenlace con faltante ≥ 5 %); S8: edad al parto < 20 años; S10: incluye los 137 registros con tipo de nacimiento no registrado; S11: OASIS con el conjunto de ajuste completo. ", NOTA_MOD, " ", ABR)
S$TB(EV, "Tabla S1b. Valores E (S5) para la RP ajustada y el límite del IC más cercano a 1", 7)
S$TB(TIPu, "Tabla S1c. Tipping-point por nuliparidad no medida (S6, sensibilidad principal): diferencia mínima de prevalencia de nuliparidad (SI − NO) que lleva el IC a incluir 1 o la RP a ≥ 1", 6.5)
S$P(sprintf("Parámetros (Vogel et al. 2015, Lancet Glob Health 2015;3:e260–70, doi:10.1016/S2214-109X(15)70094-X; Figura 2, paneles A y B; WHOMCS 2010–11, países de IDH alto y muy alto; grupos de Robson 1–2 frente a 3–4; cifras transcritas por el investigador): tasa de cesárea ponderada por tamaño de grupo G1+G2 %s %% y G3+G4 %s %%; RR nuliparidad→cesárea = %s; nuliparidad global = (G1+G2)/(G1+G2+G3+G4) = %s %%. Δ = prevalencia de nuliparidad en SI − NO; p0 = p̄ − w1·Δ (w1 = fracción SI en P2 = %s %%). Con la RP y el IC redondeados (0,86; 0,93) los umbrales serían −9,1 y −19,4 puntos; la tabla usa los valores sin redondear.",
  f_pct(VPAR$valor[1] / 100), f_pct(VPAR$valor[2] / 100), f_rp(VPAR$valor[3]), f_pct(VPAR$valor[4]), f_pct(VPAR$valor[5])))
S$TB(BYt, "Tabla S1d. Análisis bayesiano del primario (S7): Poisson log, brms + cmdstanr, 4 cadenas × 1000 iteraciones posteriores", 7)
S$TB(S8, "Tabla S1e. Primario restringido a edad al parto < 20 años (S8)", 7)
S$TB(S9, "Tabla S1f. Subgrupo Z35.6, primigesta muy joven (S9; solo descriptivo, P2)", 7)
S$TB(DG, "Tabla S1h. Diagnósticos de los modelos principales", 6)
S$P("Nota: en desenlaces muy frecuentes (posición no supina, acompañamiento, pinzamiento oportuno) algunos riesgos ajustados del modelo Poisson superan 1. La RP sigue siendo estimable con varianza robusta, pero esos riesgos individuales no tienen interpretación; se trata de desenlaces exploratorios.")
S$H1("S2. Definiciones y denominadores")
S$TB(defs, "Tabla S2a. Definiciones operativas", 6.5)
S$TB(S2, "Tabla S2b. Población, denominador, estimando y factibilidad por desenlace", 6)
S$P("Nota: ", NOTA_REANIM)
S$H1("S3. Datos faltantes")
S$TB(S3_tot, "Tabla S3a. Porcentaje faltante del desenlace por exposición (total) y marca de faltante diferencial (> 5 puntos)", 6.5)
if (nrow(S3_anio_flag)) S$TB(S3_anio_flag |> select(Desenlace, Año, `Faltante SI (%)`, `Faltante NO (%)`, `Diferencia (puntos)`),
                            "Tabla S3b. Años con faltante diferencial > 5 puntos", 6.5) else S$P("Ningún año presenta un faltante diferencial > 5 puntos.")
S$P("Tabla completa por desenlace × exposición × año: productos/csv/06_S3_faltantes.csv.")
S$H1("S4. Características de P2 por exposición")
S$TB(S4, sprintf("Tabla S4. Características de las gestaciones únicas a término sin antecedente registrado de cesárea según exposición a psicoprofilaxis obstétrica (P2, N = %s), HGDC 2018–2023.", fmtn(nrow(p2))), 8)
S$P("Datos expresados como media (DE), mediana [RIC] o n (%). SMD = diferencia estandarizada de medias, calculada por variable con el mismo método que en la Tabla 1. Los faltantes se calculan sobre el total de P2. Los porcentajes de inclusión en el modelo usan como denominador los registros elegibles de cada grupo.")
S$H1("S5. Hemorragia posparto y apego precoz por vía del parto")
S$TB(A1, "Tabla S5. Hemorragia posparto (P1T) y apego precoz (PN) según la vía del parto y la exposición, partos de feto único ≥ 37 semanas, HGDC 2018–2023: n/N (%). Solo descriptivo, sin modelo: la vía del parto es un mediador.", 7)
S$P(ABR)
S$H1("S6. Variación temporal de P2 (análisis exploratorio no preespecificado)")
S$TB(S6_anual, sprintf("Tabla S6. Participación en psicoprofilaxis y cesárea por año en P2 (N = %s). Panel A, n/N (%%).",
                       fmtn(nrow(p2))), 8)
S$TB(S6_rp, "Tabla S6, panel B. Asociación ajustada entre psicoprofilaxis y cesárea por período.", 8)
S$TB(S6_wald, "Tabla S6, panel C. Prueba global de interacción entre exposición y período.", 8)
S$P(nota_s6)
S$H1("S7. Partos pretérmino")
S$TB(PRE, sprintf("Tabla S7. Desenlaces en partos pretérmino (< 37 semanas) de feto único (n = %s), por exposición: n/N (%%). Solo descriptivo; las subpoblaciones replican las definiciones de P2, PV y PN dentro del pretérmino.", fmtn(sum(flujo$`n excluidos`[grepl("EG < 37", flujo$Exclusión)], na.rm = TRUE))), 6.5)
S$P(ABR)
S$H1("Figura S1. DAG por desenlace")
for (f in sort(list.files(DIR_FIG, pattern = "^FigS1_.*\\.png$", full.names = TRUE))) S$IMG(f, 6.5, 4.55)
S$P("Figura S1. Grafos acíclicos dirigidos por desenlace (dagitty): conjunto mínimo de ajuste, mediadores, variables no medidas (paridad, motivación, comorbilidad) y selección por diseño (EG ≥ 37 semanas; vía del parto en PV). La EG se representa como consecuencia del momento del parto y no se ajusta (Wilcox et al. 2011, doi:10.1093/aje/kwr230). ", ABR)
S$H1("Figura S2. Tipping-point por nuliparidad")
S$IMG(file.path(DIR_FIG, "FigS2_QBA_tipping_point.png"), 6.5, 3.41)
S$P(sprintf("Figura S2. RP de cesárea corregida (IC 95 %%) según la diferencia de prevalencia de nuliparidad entre expuestas y no expuestas (Δ, −40 a +40 puntos, pasos de 0,1), en P2 (N analizable = %s). Factor de sesgo de un confusor binario sin modificación de efecto; RR nuliparidad→cesárea = %s y nuliparidad global = %s %% (Vogel et al. 2015, Figura 2, WHOMCS 2010–11, IDH alto/muy alto). Líneas punteadas: Δ en que el IC incluye 1 y en que la RP = 1. ",
  fmtn(res$N[res$Variable == "CESAREA"]), dec(VPAR$valor[3], 2), pct(VPAR$valor[4], 1)), ABR)
S$H1("Figura S3. Comprobación predictiva posterior (Bayes)")
S$IMG(file.path(DIR_FIG, "FigS3_ppcheck_bayes.png"), 6.5, 3.34)
S$P("Figura S3. Comprobación predictiva posterior del modelo bayesiano del primario (cesárea, P2): proporción de cesáreas por grupo de exposición en 1000 réplicas frente a la observada. Poisson log; prior normal(0; 0,35) sobre log(RP). ", ABR)
print(S$doc, target = "productos/SUPLEMENTO.docx")

# =============================================================================
# DOCX 3: RESUMEN TÉCNICO
# =============================================================================
g <- function(d, s = NULL) res |> filter(Desenlace == d)
pr <- g("Cesárea"); ep <- g("Episiotomía"); he <- g("Hemorragia posparto"); ap <- g("Apego precoz")
sp <- sens |> filter(Desenlace == "Cesárea")
rngS <- range(sp$RP_aj[sp$Escenario != "S8: edad al parto < 20 años"])
ev_p <- r05$evalues |> filter(Desenlace == "Cesárea")
dcp <- r04$dosis_curvas |> filter(Desenlace == "Cesárea")
s8 <- sens |> filter(Escenario == "S8: edad al parto < 20 años")
he4 <- sens |> filter(Desenlace == "Hemorragia posparto", grepl("^S4", Escenario))
R <- nuevo_doc()
R$doc <- body_add_par(R$doc, "Resumen técnico — Fases 2 a 4", style = "heading 1")
R$P("Documento técnico para el equipo investigador (no es el manuscrito). Lenguaje asociativo. Todas las cifras proceden de productos/csv/.")
R$H2("Diseño y poblaciones")
npob <- estm$N_pob[estm$Variable == "CESAREA"]
R$P(sprintf("Cohorte retrospectiva de eventos obstétricos del Hospital General Docente de Calderón (HGDC) (2018–2023; P0 N = %s). Exposición: psicoprofilaxis (≥ 1 sesión frente a 0). Población primaria P2: feto único ≥ 37 semanas sin cesárea previa (N = %s; analizable con datos completos N = %s: SI %s / NO %s). Se asume independencia entre partos (no hay identificador materno).",
  fmtn(flujo$N[grepl("^P0", flujo$Paso)]), fmtn(npob), fmtn(pr$N), fmtn(pr$N_si), fmtn(pr$N_no)))
R$H2("Resultados principales")
R$Bl(sprintf("Cesárea (primario, P2): %s en SI frente a %s en NO; RP cruda %s; RP ajustada %s; DR ajustada %s por 100 partos.",
  npct(pr$n_si, pr$N_si), npct(pr$n_no, pr$N_no), ic(pr$RP_cruda, pr$RP_cruda_li, pr$RP_cruda_ls),
  ic(pr$RP_aj, pr$RP_aj_li, pr$RP_aj_ls), ic(pr$DR_aj, pr$DR_aj_li, pr$DR_aj_ls, 1)))
R$Bl(sprintf("Episiotomía (PV, condicional al parto vaginal): RP ajustada %s. Hemorragia posparto (P1T): RP ajustada %s; DR %s por 100. Apego precoz (PN): RP ajustada %s; DR %s por 100.",
  ic(ep$RP_aj, ep$RP_aj_li, ep$RP_aj_ls), ic(he$RP_aj, he$RP_aj_li, he$RP_aj_ls), ic(he$DR_aj, he$DR_aj_li, he$DR_aj_ls, 1),
  ic(ap$RP_aj, ap$RP_aj_li, ap$RP_aj_ls), ic(ap$DR_aj, ap$DR_aj_li, ap$DR_aj_ls, 1)))
R$Bl(sprintf("Dosis (exploratorio): la curva de cesárea no es monótona. La RP más baja aparece con 3 sesiones (%s) y vuelve a %s con 6+ sesiones. La ausencia de un gradiente coherente no apoya una relación dosis-respuesta y es compatible con selección o confusión.",
  ic(dcp$RP[4], dcp$li[4], dcp$ls[4]), ic(dcp$RP[7], dcp$li[7], dcp$ls[7])))
R$H2("Sensibilidad")
R$Bl(sprintf("Primario: la RP ajustada varió entre %s y %s en S1–S3 y S10. En mujeres < 20 años (S8; %s eventos): %s.",
  dec(rngS[1]), dec(rngS[2]), fmtn(s8$eventos), ic(s8$RP_aj, s8$RP_aj_li, s8$RP_aj_ls)))
R$Bl(sprintf("Valor E del primario: %s (estimación) y %s (límite del IC). Un confusor no medido asociado tanto a la exposición como a la cesárea con RR ≥ %s podría explicar la asociación observada; el límite del IC se desplazaría hasta 1 con RR ≥ %s.",
  dec(ev_p$E_punto), dec(ev_p$E_IC), dec(ev_p$E_punto), dec(ev_p$E_IC)))
tu1 <- r05$tipping_umbral[1, ]
R$Bl(sprintf("Tipping-point por nuliparidad (sensibilidad principal; RR = %s y nuliparidad global = %s %% de Vogel 2015, Figura 2, WHOMCS, IDH alto/muy alto): si las expuestas tienen más nulíparas que las no expuestas, la corrección aleja la RP de 1. El IC incluye 1 si las expuestas tienen %s puntos menos de nulíparas (raíz exacta %s), y la RP llega a 1 con %s puntos menos (exacta %s) (Tabla S1c).",
  dec(VPAR$valor[3], 2), pct(VPAR$valor[4], 1), f_um(-100 * tu1$Delta_IC_incluye_1), f_um(-100 * tu1$Delta_IC_exacto),
  f_um(-100 * tu1$Delta_RP_cruza_1), f_um(-100 * tu1$Delta_RP_exacto)))
R$Bl(sprintf("Bayes (prior escéptico normal(0; 0,35) sobre log RP): RP posterior %s; P(RP < 0,90) = %s; R-hat máximo %s; ESS bulk mínimo %s; %s divergencias.",
  ic(BY$RP_mediana, BY$RP_CrI_li, BY$RP_CrI_ls), f_prob(BY$P_RP_lt_090), f_rhat(BY$Rhat_max), f_ess(BY$ESS_bulk_min), fmtn(BY$divergencias)))
R$Bl(sprintf("Hemorragia (faltante %s): con los escenarios extremos (S4), RP %s (faltantes = 0) y %s (faltantes = 1). La asociación positiva no es robusta al supuesto sobre los faltantes.",
  "≈ 6 %", ic(he4$RP_aj[1], he4$RP_aj_li[1], he4$RP_aj_ls[1]), ic(he4$RP_aj[2], he4$RP_aj_li[2], he4$RP_aj_ls[2])))
R$H2("Limitaciones técnicas")
R$Bl("Sin acceso a la paridad. En P2 (sin cesárea previa), la variación de paridad se limita a nulíparas frente a multíparas sin cesárea previa (análogo a Robson 1–2 frente a 3–4). Ningún desenlace es identificable con las variables medidas según los DAG.")
R$Bl("La restricción a ≥ 37 semanas condiciona en una consecuencia del momento del parto: abre caminos de selección (p. ej., PSICO → momento del parto ← cesárea programada) que no pueden eliminarse (Wilcox et al. 2011, doi:10.1093/aje/kwr230). Se adoptó para mitigar el sesgo de tiempo inmortal; sin la fecha de las sesiones no se puede modelar la exposición como dependiente del tiempo.")
R$Bl("Edad: EDAD_ALT tiene un error de ±1 año; FECHA NACIMI. MADRE tiene errores de origen. En las fechas hay intercambio día/mes (solo el año es fiable).")
R$Bl("Cesárea previa con sensibilidad desconocida (solo si se codificó O34.2/O75.7). Hemorragia: dato clínico dicotómico sin volumen. Estimandos de episiotomía y OASIS condicionados al parto vaginal (sesgo de colisionador por paridad).")
R$Bl("Errores estándar sin agrupar: los embarazos repetidos de una misma mujer no son identificables. Los exploratorios no tienen corrección por multiplicidad.")
R$H2("Pendiente")
R$Bl("Verificación de las cifras de Vogel 2015 (Figura 2) contra el artículo: transcritas por el investigador, no cotejadas por el analista.")
R$Bl("Referencias para las aristas de los DAG (salvo la EG): [FALTA].")
print(R$doc, target = "productos/RESUMEN_TECNICO.docx")

writeLines(capture.output(sessionInfo()), "productos/sessionInfo_06_tablas_figuras.txt")
log_cambio(c("- 06_tablas_figuras.R: TABLAS_FIGURAS.docx, SUPLEMENTO.docx, RESUMEN_TECNICO.docx; Figuras 2–3 (PNG 600 dpi + TIFF); CSV 06_*.csv."))
cat("OK 06\n")
