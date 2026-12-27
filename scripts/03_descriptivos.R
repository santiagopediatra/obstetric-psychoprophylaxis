# =============================================================================
# 03_descriptivos.R — FASE 3a: Tabla 1 (P0 y P2) con SMD; faltantes por
# desenlace × exposición × año; descripción de pretérmino (sensibilidad descriptiva)
# =============================================================================
source("scripts/00_funciones.R")
suppressPackageStartupMessages(library(tableone))
dat  <- readRDS(F_DAT); spec <- readRDS(F_SPEC); est <- spec$est
OUT <- list()

# ---- Tabla 1 ---------------------------------------------------------------
source("scripts/00_tabla1.R")
dat <- variables_tabla1(dat)
OUT$tabla1_P0 <- tabla1(dat, VARS_TABLA1)
OUT$tabla1_P2 <- tabla1(dat |> filter(P2), VARS_TABLA1_P2)
smd_raw <- ExtractSmd(CreateTableOne(vars = VARS_TABLA1, strata = "PSICO", data = dat, test = FALSE))
OUT$smd_P0 <- tibble(Variable = rownames(smd_raw), SMD = as.numeric(smd_raw[, 1]))

# ---- Faltantes por desenlace × exposición × año --------------------------------
falt <- lapply(seq_len(nrow(est)), function(i) {
  e <- est[i, ]
  pobl <- dat[[e$pob]] & (e$var != "APGAR5_MENOR7" | !(dat$ANIO %in% 2021))
  d <- dat[pobl, ]
  bind_rows(
    d |> group_by(PSICO) |> summarise(N = n(), faltante = mean(is.na(.data[[e$var]]))) |> mutate(Año = "Total"),
    d |> group_by(Año = as.character(ANIO), PSICO) |> summarise(N = n(), faltante = mean(is.na(.data[[e$var]])), .groups = "drop")
  ) |> mutate(Desenlace = e$Desenlace, Población = e$pob, Jerarquía = e$Jerarquía)
}) |> bind_rows()
OUT$faltantes_largo <- falt
OUT$faltantes <- falt |> select(Jerarquía, Desenlace, Población, Año, PSICO, faltante) |>
  pivot_wider(names_from = PSICO, values_from = faltante) |>
  mutate(dif_puntos = 100 * (SI - NO), diferencial = abs(dif_puntos) > 5)
OUT$faltante_diferencial <- OUT$faltantes |> filter(Año == "Total") |> select(Desenlace, SI, NO, dif_puntos, diferencial)

# ---- Pretérmino: sensibilidad descriptiva --------------------------------------
pre <- dat |> filter(PRET)
OUT$pretermino <- lapply(seq_len(nrow(est)), function(i) {
  e <- est[i, ]
  base <- switch(e$pob, P2 = !pre$CESAREA_PREVIA, PV = pre$VAGINAL, PN = pre$NACIDO_VIVO %in% "SI", P1T = rep(TRUE, nrow(pre)))
  d <- pre[base & !is.na(pre[[e$var]]) & (e$var != "APGAR5_MENOR7" | !(pre$ANIO %in% 2021)), ]
  tibble(Jerarquía = e$Jerarquía, Desenlace = e$Desenlace,
         `Población (pretérmino)` = e$pob,
         n_si = sum(d[[e$var]][d$PSICO == "SI"] == 1), N_si = sum(d$PSICO == "SI"),
         n_no = sum(d[[e$var]][d$PSICO == "NO"] == 1), N_no = sum(d$PSICO == "NO"))
}) |> bind_rows()
OUT$pretermino_sesiones <- pre |> count(PSICO, SESIONES_CAT) |> group_by(PSICO) |> mutate(p = n / sum(n))

# ---- A1: hemorragia (P1T) y apego precoz (PN) por vía del parto (descriptivo) ----
via_lab <- function(d) ifelse(d$TIPO_PARTO %in% "CESAREA", "Cesárea", ifelse(d$VAGINAL, "Vaginal", NA))
OUT$A1_via_parto <- bind_rows(
  dat |> filter(P1T) |> mutate(Via = via_lab(pick(everything()))) |> filter(!is.na(Via), !is.na(HEMORRAGIA)) |>
    group_by(Via, PSICO) |> summarise(n = sum(HEMORRAGIA == 1), N = n(), .groups = "drop") |>
    mutate(Desenlace = "Hemorragia posparto", Población = "P1T"),
  dat |> filter(PN) |> mutate(Via = via_lab(pick(everything()))) |> filter(!is.na(Via), !is.na(APEGO_PRECOZ)) |>
    group_by(Via, PSICO) |> summarise(n = sum(APEGO_PRECOZ == 1), N = n(), .groups = "drop") |>
    mutate(Desenlace = "Apego precoz", Población = "PN")) |>
  mutate(p = n / N) |> select(Desenlace, Población, Via, PSICO, n, N, p)

for (k in names(OUT)) write_excel_csv(OUT[[k]], file.path(DIR_CSV, paste0("03_", k, ".csv")))
saveRDS(OUT, "bases_derivadas/RESULTADOS_03_DESCRIPTIVOS.rds")
writeLines(capture.output(sessionInfo()), "productos/sessionInfo_03_descriptivos.txt")
log_cambio(c("- 03_descriptivos.R: Tabla 1 (P0, P2) con SMD (tableone), faltantes por desenlace × exposición × año, pretérmino descriptivo.",
             "- Salidas: productos/csv/03_*.csv, bases_derivadas/RESULTADOS_03_DESCRIPTIVOS.rds"))
cat("OK 03\n")
print(OUT$faltante_diferencial, n = 30)
print(OUT$smd_P0)
