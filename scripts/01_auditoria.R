# =============================================================================
# 01_auditoria.R — FASE 1: Auditoría de la cohorte de psicoprofilaxis obstétrica
# Hospital General Docente de Calderón (HGDC) 2018–2023
# -----------------------------------------------------------------------------
# - Solo lectura de las fuentes (bases_limpias/). Se verifica el MD5 antes/después.
# - No ejecuta modelos inferenciales.
# - Derivaciones de auditoría -> bases_derivadas/ + LOG_CAMBIOS.md
# - Producto: productos/AUDITORIA_PSICOPROFILAXIS.docx
# =============================================================================

suppressPackageStartupMessages({
  library(dplyr); library(tidyr); library(stringr); library(tibble)
  library(officer); library(flextable)
})
set.seed(20181)
options(dplyr.summarise.inform = FALSE)

# Ruta del proyecto (ejecutar desde la raíz del proyecto)
F_ANA <- "bases_limpias/COHORTE_PSICOPROFILAXIS_2018_2023.rds"
F_MAE <- "bases_limpias/BASE_OBSTETRICA_LIMPIA_2018_2023.rds"
dir.create("bases_derivadas", showWarnings = FALSE)
dir.create("productos", showWarnings = FALSE)

md5_ini <- tools::md5sum(c(F_ANA, F_MAE))
a <- readRDS(F_ANA)
m <- readRDS(F_MAE)

# ---- utilidades ---------------------------------------------------------------
pct  <- function(x, d = 1) formatC(100 * x, format = "f", digits = d, decimal.mark = ",")
fmtn <- function(x) formatC(round(x), format = "d", big.mark = ".", decimal.mark = ",")
np   <- function(n, N, d = 1) sprintf("%s (%s %%)", fmtn(n), pct(n / N, d))
norm_txt <- function(x) {
  x <- toupper(trimws(x))
  x <- iconv(x, from = "UTF-8", to = "ASCII//TRANSLIT")
  x
}
SENTINELAS <- c("", "0", "NA", "SD", "S/D", "SIN DATO", "SIN DATOS", "SE IGNORA",
                "#REF!", "N/A", "°")
a_na <- function(x) { y <- norm_txt(x); y[y %in% SENTINELAS] <- NA; y }

# Fechas MM-DD-YY. "12-30-99" = fecha cero de Excel (relleno) -> NA.
FILL_FECHA <- "12-30-99"
parse_mdy <- function(x) {
  ok <- !is.na(x) & grepl("^\\d{2}-\\d{2}-\\d{2}$", x) & x != FILL_FECHA
  out <- as.Date(rep(NA_character_, length(x)))
  out[ok] <- as.Date(x[ok], format = "%m-%d-%y")   # NA si día/mes imposible
  out
}
estado_fecha <- function(x) {
  case_when(
    is.na(x)                                ~ "NA",
    x == FILL_FECHA                         ~ "Relleno 12-30-99",
    x == "0"                                ~ "Cero",
    !grepl("^\\d{2}-\\d{2}-\\d{2}$", x)     ~ "Otro formato",
    is.na(as.Date(x, format = "%m-%d-%y"))  ~ "MM-DD-YY imposible",
    TRUE                                    ~ "MM-DD-YY válida"
  )
}
smd_bin <- function(x, g) { # x lógico, g lógico (TRUE = SI)
  p1 <- mean(x[g], na.rm = TRUE); p0 <- mean(x[!g], na.rm = TRUE)
  (p1 - p0) / sqrt((p1 * (1 - p1) + p0 * (1 - p0)) / 2)
}
smd_cont <- function(x, g) {
  m1 <- mean(x[g], na.rm = TRUE); m0 <- mean(x[!g], na.rm = TRUE)
  (m1 - m0) / sqrt((var(x[g], na.rm = TRUE) + var(x[!g], na.rm = TRUE)) / 2)
}

# Contenedor del informe
R <- list()          # tablas
TX <- list()         # cifras para el texto

# =============================================================================
# 0. Verificaciones básicas
# =============================================================================
stopifnot(nrow(a) == 23613, nrow(m) == 23621)
stopifnot(identical(names(a), names(m)))
tab_psico <- table(a$PSICO_VALIDADA)
stopifnot(tab_psico[["SI"]] == 19533, tab_psico[["NO"]] == 4080)
ses <- suppressWarnings(as.integer(a$SESIONES))
stopifnot(!anyNA(ses))
equiv_ok <- all((ses == 0) == (a$PSICO_VALIDADA == "NO"))
stopifnot(equiv_ok)
TX$equiv <- equiv_ok
TX$psico_raw_igual <- all(a$PSICOPROFILAXIS == a$PSICO_VALIDADA)

R$t0 <- tibble(
  Verificación = c("N base analítica", "N base maestra",
                   "PSICO_VALIDADA = SI", "PSICO_VALIDADA = NO",
                   "SESIONES == 0  ⇔  PSICO_VALIDADA == 'NO'",
                   "PSICOPROFILAXIS (cruda) idéntica a PSICO_VALIDADA",
                   "Columnas idénticas en ambas bases",
                   "Filas exactamente duplicadas (analítica)"),
  Resultado = c(fmtn(nrow(a)), fmtn(nrow(m)), fmtn(tab_psico[["SI"]]),
                fmtn(tab_psico[["NO"]]),
                ifelse(equiv_ok, "Se cumple en el 100 % de filas", "NO se cumple"),
                ifelse(TX$psico_raw_igual, "Sí", "No"),
                ifelse(identical(names(a), names(m)), "Sí (112)", "No"),
                fmtn(sum(duplicated(a))))
)

# Identificador de fila (no existe ID): orden de la base analítica
a$ROW_ID <- seq_len(nrow(a))

# =============================================================================
# 3. Fechas (se hace antes porque el año se usa en otras secciones)
# =============================================================================
vars_fecha <- c("FECHA EVENTO", "FECHA NACIMIENTO", "FECHA DE PROCEDIMIENTO",
                "FECHA DE EGRESO", "FECHA NACIMI. MADRE")
R$t3a <- lapply(vars_fecha, function(v) {
  e <- estado_fecha(a[[v]])
  as_tibble(as.list(table(factor(e, levels = c("MM-DD-YY válida", "Relleno 12-30-99",
      "Cero", "Otro formato", "MM-DD-YY imposible", "NA")))))
}) |> bind_rows() |> mutate(Variable = vars_fecha, .before = 1) |>
  mutate(`% válida` = pct(`MM-DD-YY válida` / nrow(a)))

# Ambigüedad del orden día/mes
fe_ok <- grepl("^\\d{2}-\\d{2}-\\d{2}$", a$`FECHA EVENTO`)
TX$fe_p1_gt12 <- sum(as.integer(substr(a$`FECHA EVENTO`[fe_ok], 1, 2)) > 12)
TX$fe_p2_gt12 <- sum(as.integer(substr(a$`FECHA EVENTO`[fe_ok], 4, 5)) > 12)

f_ev  <- parse_mdy(a$`FECHA EVENTO`)
f_nac <- parse_mdy(a$`FECHA NACIMIENTO`)
f_pro <- parse_mdy(a$`FECHA DE PROCEDIMIENTO`)
f_egr <- parse_mdy(a$`FECHA DE EGRESO`)
f_fnm <- parse_mdy(a$`FECHA NACIMI. MADRE`)
# Siglo de la fecha de nacimiento materna: R asigna 00–68 -> 20xx; corregir si
# la madre "naciera" después del parto.
ref_anio <- as.integer(format(coalesce(f_nac, f_ev, f_egr), "%Y"))
fnm_y <- as.integer(format(f_fnm, "%Y"))
fix <- !is.na(fnm_y) & !is.na(ref_anio) & fnm_y > ref_anio - 9
f_fnm[fix] <- as.Date(sprintf("%d-%s", fnm_y[fix] - 100, format(f_fnm[fix], "%m-%d")))

en_ventana <- function(d) !is.na(d) & d >= as.Date("2018-01-01") & d <= as.Date("2023-12-31")
yr <- function(d) as.integer(format(d, "%Y"))

R$t3b <- tibble(Año = c(2018:2023, "Fuera de 2018–2023", "No parseable / relleno"))
for (nm in c("FECHA EVENTO" = "f_ev", "FECHA NACIMIENTO" = "f_nac",
             "FECHA DE EGRESO" = "f_egr")) {
  d <- get(nm)
  col <- c(sapply(2018:2023, function(y) sum(yr(d) == y, na.rm = TRUE)),
           sum(!is.na(d) & !en_ventana(d)), sum(is.na(d)))
  R$t3b[[names(which(c("FECHA EVENTO" = "f_ev", "FECHA NACIMIENTO" = "f_nac",
                         "FECHA DE EGRESO" = "f_egr") == nm))]] <- fmtn(col)
}

# Fechas imposibles / incoherentes
dif_ev_nac <- as.numeric(f_ev - f_nac)
dif_egr_nac <- as.numeric(f_egr - f_nac)
R$t3c <- tibble(
  Chequeo = c("FECHA EVENTO fuera de 2018–2023 (parseable)",
              "FECHA NACIMIENTO (RN) fuera de 2018–2023 (parseable)",
              "FECHA DE EGRESO fuera de 2018–2023 (parseable)",
              "Egreso anterior al nacimiento",
              "Egreso > 42 días después del nacimiento",
              "FECHA EVENTO y FECHA NACIMIENTO ambas válidas",
              "  … idénticas",
              "  … diferencia de 1 día",
              "  … diferencia > 1 día",
              "Fecha de nacimiento materna implausible (edad calculada < 10 o > 55 años)"),
  n = c(sum(!is.na(f_ev) & !en_ventana(f_ev)),
        sum(!is.na(f_nac) & !en_ventana(f_nac)),
        sum(!is.na(f_egr) & !en_ventana(f_egr)),
        sum(dif_egr_nac < 0, na.rm = TRUE),
        sum(dif_egr_nac > 42, na.rm = TRUE),
        sum(!is.na(dif_ev_nac)),
        sum(dif_ev_nac == 0, na.rm = TRUE),
        sum(abs(dif_ev_nac) == 1, na.rm = TRUE),
        sum(abs(dif_ev_nac) > 1, na.rm = TRUE),
        NA_integer_)
)
edad_calc <- floor(as.numeric(coalesce(f_nac, f_egr) - f_fnm) / 365.25)
R$t3c$n[10] <- sum(edad_calc < 10 | edad_calc > 55, na.rm = TRUE)
R$t3c$n <- fmtn(R$t3c$n)

# Propuesta (NO aplicada como sustitución hasta aprobación):
# PROP_FECHA_PARTO = FECHA NACIMIENTO (RN) válida en ventana; si no, FECHA EVENTO;
# si no, FECHA DE EGRESO. Es una sustitución de fuente documentada, no una imputación.
prop_fecha <- as.Date(ifelse(en_ventana(f_nac), f_nac,
                       ifelse(en_ventana(f_ev), f_ev,
                       ifelse(en_ventana(f_egr), f_egr, NA))), origin = "1970-01-01")
prop_fuente <- case_when(en_ventana(f_nac) ~ "FECHA NACIMIENTO",
                         en_ventana(f_ev)  ~ "FECHA EVENTO",
                         en_ventana(f_egr) ~ "FECHA DE EGRESO",
                         TRUE ~ "Sin fecha válida")
ANIO <- yr(prop_fecha)
TX$fe_valid <- sum(en_ventana(f_ev)); TX$prop_valid <- sum(!is.na(prop_fecha))
R$t3d <- as.data.frame(table(Fuente = prop_fuente)) |> as_tibble() |>
  mutate(`%` = pct(Freq / nrow(a)), Freq = fmtn(Freq)) |> rename(n = Freq)

# Ambigüedad día/mes: el primer componente nunca supera 12, pero cuando ambos son
# ≤ 12 el orden no es verificable.
R$t3e <- lapply(vars_fecha, function(v) {
  x <- a[[v]]; ok <- !is.na(x) & grepl("^\\d{2}-\\d{2}-\\d{2}$", x) & x != FILL_FECHA
  p1 <- as.integer(substr(x[ok], 1, 2)); p2 <- as.integer(substr(x[ok], 4, 5))
  tibble(Variable = v, `Fechas válidas` = fmtn(sum(ok)),
         `1.er componente > 12` = fmtn(sum(p1 > 12)), `2.º componente > 12` = fmtn(sum(p2 > 12)),
         `Ambos ≤ 12 (ambigua)` = np(sum(p1 <= 12 & p2 <= 12), sum(ok)))
}) |> bind_rows()
swap_dm <- function(d) { # intercambia día y mes cuando el día es ≤ 12
  out <- d; ok <- !is.na(d) & as.integer(format(d, "%d")) <= 12
  out[ok] <- as.Date(sprintf("%s-%s-%s", format(d[ok], "%Y"), format(d[ok], "%d"), format(d[ok], "%m")))
  out
}
coh <- function(e, n) { x <- as.numeric(e - n); !is.na(x) & x >= 0 & x <= 42 }
c_00 <- coh(f_egr, f_nac); c_e <- coh(swap_dm(f_egr), f_nac)
c_n <- coh(f_egr, swap_dm(f_nac)); c_en <- coh(swap_dm(f_egr), swap_dm(f_nac))
ambas <- !is.na(f_egr) & !is.na(f_nac)
R$t3f <- tibble(
  `Relación egreso − nacimiento (0–42 días)` = c(
    "Coherente tal como está registrada",
    "Coherente solo tras intercambiar día/mes en una o ambas fechas",
    "Incoherente bajo cualquier interpretación"),
  n = c(sum(ambas & c_00), sum(ambas & !c_00 & (c_e | c_n | c_en)),
        sum(ambas & !c_00 & !c_e & !c_n & !c_en))) |>
  mutate(`%` = pct(n / sum(ambas)), n = fmtn(n))
TX$swap_n <- sum(ambas & !c_00 & (c_e | c_n | c_en)); TX$ambas <- sum(ambas)
TX$incoh_n <- sum(ambas & !c_00 & !c_e & !c_n & !c_en)
TX$fe_fn_ident <- mean(dif_ev_nac == 0, na.rm = TRUE)

# Edad materna: EDAD_VALIDADA frente a la edad calculada al parto y a fechas fijas
EDAD_AL_PARTO <- floor(as.numeric(prop_fecha - f_fnm) / 365.25)
edad_ref <- function(ref) floor(as.numeric(as.Date(ref) - f_fnm) / 365.25)
R$t3g <- tibble(
  `Referencia para calcular la edad desde FECHA NACIMI. MADRE` =
    c("Fecha del parto (propuesta)", "30/06/2024", "31/12/2024", "30/06/2025"),
  `EDAD_VALIDADA idéntica` = sapply(list(EDAD_AL_PARTO, edad_ref("2024-06-30"),
                                         edad_ref("2024-12-31"), edad_ref("2025-06-30")),
                                    function(e) pct(mean(a$EDAD_VALIDADA == e, na.rm = TRUE))),
  `|diferencia| ≤ 1 año` = sapply(list(EDAD_AL_PARTO, edad_ref("2024-06-30"),
                                       edad_ref("2024-12-31"), edad_ref("2025-06-30")),
                                  function(e) pct(mean(abs(a$EDAD_VALIDADA - e) <= 1, na.rm = TRUE))))
R$t3h <- tibble(Año = ANIO, d = a$EDAD_VALIDADA - EDAD_AL_PARTO) |> filter(!is.na(Año), !is.na(d)) |>
  group_by(Año) |> summarise(N = fmtn(n()), `Mediana (EDAD_VALIDADA − edad al parto)` = median(d),
                             `P5–P95` = sprintf("%d a %d", as.integer(quantile(d, .05)), as.integer(quantile(d, .95))))
TX$edad_match_2024 <- mean(abs(a$EDAD_VALIDADA - edad_ref("2024-12-31")) <= 1, na.rm = TRUE)
TX$edad_calc_n <- sum(!is.na(EDAD_AL_PARTO))

# =============================================================================
# 1. Unidad de análisis y gemelares
# =============================================================================
tn <- a$TIPO_NACIMIENTO_VALIDADO
R$t1a <- a |> mutate(TIPO = tn) |> group_by(`TIPO_NACIMIENTO_VALIDADO` = TIPO) |>
  summarise(n = n(),
            `PESO_RN2 presente` = sum(!is.na(PESO_RN2)),
            `SEXO_RN2 presente` = sum(!is.na(SEXO_RN2)),
            `TALLA_RN2 presente` = sum(!is.na(TALLA_RN2)),
            `APGAR_RN2 presente` = sum(!is.na(APGAR_1_RN2)),
            `SEXO crudo con "/" o "*2"` = sum(grepl("/|\\*2", SEXO))) |>
  arrange(desc(n))
TX$n_gem <- sum(tn %in% c("GEMELAR", "MULTIPLE"))
TX$n_gem_peso2 <- sum(tn %in% c("GEMELAR", "MULTIPLE") & !is.na(a$PESO_RN2))
TX$n_tn_ambig <- sum(!tn %in% c("UNICO", "GEMELAR", "MULTIPLE"))
TX$n_unico_rn2 <- sum(tn == "UNICO" & !is.na(a$PESO_RN2))

# Variables neonatales almacenadas solo para RN1 (una columna) en gemelares
R$t1b <- tibble(
  `Dato neonatal` = c("Peso", "Sexo", "Talla", "Apgar 1 / Apgar 5", "Nacido vivo",
                      "Reanimación, pinzamiento, apego, lactancia", "Edad gestacional"),
  RN1 = c("PESO_RN1_VALIDADO", "SEXO_RN1", "TALLA_RN1_VALIDADA",
          "APGAR_1_RN1 / APGAR_2_RN1", "NACIDO_VIVO_VALIDADO (único campo)",
          "Campo único por evento", "EG_VALIDADA (común)"),
  RN2 = c("PESO_RN2", "SEXO_RN2", "TALLA_RN2_VALIDADA", "APGAR_1_RN2 / APGAR_2_RN2",
          "No existe", "No existe", "EG_VALIDADA (común)")
)

# =============================================================================
# 2. Pseudo-ID materno
# =============================================================================
lugar <- a_na(a$`LUGAR DE NACIMIENTO`)
fnm_raw <- a$`FECHA NACIMI. MADRE`
fnm_valida <- !is.na(f_fnm)
fnm_0101 <- fnm_valida & format(f_fnm, "%m-%d") == "01-01"
pid_ok <- fnm_valida & !is.na(lugar) & !fnm_0101
PSEUDO_ID <- ifelse(pid_ok, paste(format(f_fnm, "%Y-%m-%d"), lugar, sep = "|"), NA)

TX$pid_fill <- sum(fnm_raw == FILL_FECHA, na.rm = TRUE)
TX$pid_fnm_inv <- sum(!fnm_valida)
TX$pid_0101 <- sum(fnm_0101)
TX$pid_lugar_na <- sum(is.na(lugar))
TX$pid_ok <- sum(pid_ok)

pid_tab <- table(PSEUDO_ID)
TX$pid_grupos_rep <- sum(pid_tab >= 2)
TX$pid_filas_rep <- sum(pid_tab[pid_tab >= 2])
k_pid <- pmin(as.integer(pid_tab), 4)
R$t2a <- tibble(`Filas por pseudo-ID` = c("1", "2", "3", "≥4"),
                `N pseudo-ID` = fmtn(sapply(1:4, function(k) sum(k_pid == k))),
                `N filas` = fmtn(sapply(1:4, function(k) sum(as.integer(pid_tab)[k_pid == k]))))

# Pares dentro de pseudo-ID: intervalo entre partos bajo las 4 interpretaciones
# día/mes de ambas fechas (por la ambigüedad documentada en la sección 3)
d_pid <- tibble(ROW_ID = a$ROW_ID, PSEUDO_ID, fecha = prop_fecha, fecha_sw = swap_dm(prop_fecha),
                edad = a$EDAD_VALIDADA, psico = a$PSICO_VALIDADA,
                tipo = a$TIPO_PARTO_VALIDADO, peso = a$PESO_RN1_VALIDADO) |>
  filter(!is.na(PSEUDO_ID)) |> group_by(PSEUDO_ID) |> filter(n() >= 2) |> ungroup()
pares <- d_pid |> inner_join(d_pid, by = "PSEUDO_ID", suffix = c(".1", ".2"),
                             relationship = "many-to-many") |>
  filter(ROW_ID.1 < ROW_ID.2) |>
  mutate(int = abs(as.numeric(fecha.2 - fecha.1)),
         i2 = abs(as.numeric(fecha_sw.2 - fecha.1)), i3 = abs(as.numeric(fecha.2 - fecha_sw.1)),
         i4 = abs(as.numeric(fecha_sw.2 - fecha_sw.1)),
         imin = pmin(int, i2, i3, i4), imax = pmax(int, i2, i3, i4),
         clase = case_when(is.na(int) ~ "Sin fecha de parto",
                           int == 0 ~ "Mismo día (duplicado o gemelar en 2 filas)",
                           imax < 168 ~ "< 168 días con cualquier lectura (biológicamente incompatible)",
                           imin >= 168 ~ "≥ 168 días con cualquier lectura (compatible)",
                           TRUE ~ "Indeterminado por la ambigüedad día/mes"))
R$t2b <- pares |> group_by(`Intervalo entre partos` = clase) |>
  summarise(Pares = n(),
            `Exposición discordante (SI/NO)` = np(sum(psico.1 != psico.2), n()),
            `Mismo tipo de parto` = np(sum(tipo.1 == tipo.2, na.rm = TRUE), n())) |>
  mutate(Pares = fmtn(Pares))
TX$pares_tot <- nrow(pares)
TX$pares_mismo_dia <- sum(pares$clase == "Mismo día (duplicado o gemelar en 2 filas)")
TX$pares_mismo_dia_mismopeso <- sum(pares$clase == "Mismo día (duplicado o gemelar en 2 filas)" &
                                    pares$peso.1 == pares$peso.2, na.rm = TRUE)
TX$pares_incompat <- sum(pares$clase == "< 168 días con cualquier lectura (biológicamente incompatible)")
TX$pares_compat <- sum(pares$clase == "≥ 168 días con cualquier lectura (compatible)")
TX$pares_indet <- sum(pares$clase == "Indeterminado por la ambigüedad día/mes")

# Colisiones esperadas por azar: pares que comparten fecha de nacimiento exacta
# dentro de cada celda lugar × año de nacimiento, si la fecha fuese uniforme
# en el año (supuesto simplificador; el amontonamiento real lo aumentaría).
esp <- tibble(lugar, anio = yr(f_fnm))[pid_ok, ] |> count(lugar, anio) |>
  summarise(E = sum(n * (n - 1) / 2) / 365.25) |> pull(E)
TX$pares_esperados_azar <- esp
# Pares observados (todas las combinaciones)
TX$pares_obs <- sum(choose(as.integer(pid_tab), 2))
TX$lugar_ecuador <- sum(lugar %in% "ECUADOR")
TX$lugar_pichincha <- sum(lugar %in% "PICHINCHA")
R$t2c <- tibble(Año = ANIO, L = case_when(lugar %in% "ECUADOR" ~ "ECUADOR",
                                          lugar %in% c("PICHINCHA", "QUITO") ~ "PICHINCHA/QUITO",
                                          is.na(lugar) ~ "Sin dato",
                                          TRUE ~ "Otra provincia / país")) |>
  filter(!is.na(Año)) |> count(Año, L) |> group_by(Año) |>
  mutate(v = pct(n / sum(n))) |> select(-n) |>
  pivot_wider(names_from = L, values_from = v, values_fill = "0,0")

# =============================================================================
# 4. Paridad y cesárea previa
# =============================================================================
cie_cols <- c("CIE 10...12", "CIE 10...14", "CIE 10...66", "CIE 10...68")
CIE <- sapply(cie_cols, function(v) toupper(gsub("[^A-Za-z0-9]", "", a[[v]])))
any_code <- function(pref) apply(CIE, 1, function(r) any(startsWith(r, pref), na.rm = TRUE))
col_code <- function(pref) colSums(substr(CIE, 1, nchar(pref)) == pref, na.rm = TRUE)

codigos <- tribble(
  ~Código, ~Descripción,
  "O342", "Atención materna por cicatriz uterina debida a cirugía previa",
  "O757", "Parto vaginal posterior a una cesárea previa",
  "Z354", "Supervisión de embarazo con gran multiparidad",
  "Z355", "Supervisión de primigesta añosa",
  "Z356", "Supervisión de primigesta muy joven",
  "O30",  "Embarazo múltiple (código de ingreso/egreso)",
  "O364", "Atención materna por muerte intrauterina"
)
R$t4a <- codigos |> rowwise() |>
  mutate(`Ingreso 1` = col_code(Código)[1], `Ingreso 2` = col_code(Código)[2],
         `Egreso 1` = col_code(Código)[3], `Egreso 2` = col_code(Código)[4],
         `Filas con el código (cualquier campo)` = sum(any_code(Código))) |> ungroup()

txt_all <- norm_txt(do.call(paste, a[, c("DIAG. INGRESO 1", "DIAG. INGRESO 2",
                                          "DIAG. EGRESO 1", "DIAG. EGRESO 2",
                                          "OBSERVACIONES", "COMPLICACION")]))
R$t4b <- tibble(`Patrón textual` = c("PRIMIGESTA", "MULTIPARA / GRAN MULTIPARIDAD",
                                     "NULIPARA", "PRIMIPARA", "Gx / Px (p. ej., G2P1)",
                                     "CICATRIZ UTERINA", "CESAREA ANTERIOR / PREVIA"),
                regex = c("PRIMIGESTA", "MULTIPAR", "NULIPAR", "PRIMIPAR",
                          "\\bG[0-9]+\\s*P[0-9]+", "CICATRIZ UTERINA",
                          "CESAREA (ANTERIOR|PREVIA)")) |>
  rowwise() |> mutate(`Filas` = sum(grepl(regex, txt_all))) |> ungroup() |> select(-regex)

CES_PREVIA <- any_code("O342") | any_code("O757")
TX$ces_prev <- sum(CES_PREVIA)
R$t4c <- tibble(tipo = coalesce(a$TIPO_PARTO_VALIDADO, "NA"), cp = CES_PREVIA) |>
  group_by(`Tipo de parto` = tipo) |>
  summarise(N = n(), `Cesárea previa (O34.2 u O75.7)` = np(sum(cp), n()))
TX$paridad_existe <- FALSE

# =============================================================================
# 5. Validez de la exposición
# =============================================================================
ctrl <- a$CONTROLES_VALIDADO
R$t5a <- as.data.frame.matrix(table(
  Controles = cut(ctrl, c(-Inf, 0, 2, 4, 6, 8, 12, Inf),
                  labels = c("0", "1–2", "3–4", "5–6", "7–8", "9–12", ">12")) |>
    addNA(ifany = TRUE) |> `levels<-`(c("0", "1–2", "3–4", "5–6", "7–8", "9–12", ">12", "NA")),
  Sesiones = ses)) |> rownames_to_column("Controles \\ Sesiones") |> as_tibble()
TX$si_0ctrl <- sum(a$PSICO_VALIDADA == "SI" & ctrl %in% 0)
TX$no_0ctrl <- sum(a$PSICO_VALIDADA == "NO" & ctrl %in% 0)
TX$ses_gt_ctrl <- sum(ses > ctrl, na.rm = TRUE)
TX$ctrl_gt12 <- sum(ctrl > 12, na.rm = TRUE)
TX$ses_7_9 <- sum(ses >= 7)
i7 <- which(ses >= 7)
R$t5b <- tibble(Fila = a$ROW_ID[i7], Año = ANIO[i7], Sesiones = ses[i7], Controles = ctrl[i7],
                `EG (sem)` = formatC(a$EG_VALIDADA[i7], format = "f", digits = 1, decimal.mark = ","), `Tipo de parto` = a$TIPO_PARTO_VALIDADO[i7],
                Edad = a$EDAD_VALIDADA[i7], `Fecha parto` = format(prop_fecha[i7], "%Y-%m-%d"))
# Gradiente sesiones–EG (evidencia de tiempo inmortal)
R$t5c <- tibble(eg = cut(a$EG_VALIDADA, c(0, 32, 34, 37, 39, 41, 50), right = FALSE,
                         labels = c("<32", "32–33", "34–36", "37–38", "39–40", "≥41")),
                ses, psico = a$PSICO_VALIDADA == "SI") |>
  filter(!is.na(eg)) |> group_by(`EG (semanas)` = eg) |>
  summarise(N = fmtn(n()), `PSICO = SI` = pct(mean(psico)),
            `Sesiones, media` = formatC(mean(ses), format = "f", digits = 1, decimal.mark = ","),
            `6+ sesiones (%)` = pct(mean(ses >= 6)))
TX$var_fecha_sesion <- any(grepl("SESION|PSICO", names(a)) &
                           grepl("FECHA", names(a)))

# =============================================================================
# 6. Completitud de desenlaces
# =============================================================================
desenlaces <- c(
  TIPO_PARTO_VALIDADO = "Tipo de parto",
  EPISIOTOMIA_VALIDADA = "Episiotomía", DESGARRO_VALIDADO = "Desgarro (grado)",
  POSICION_PARTO_VALIDADA = "Posición en el parto",
  HEMORRAGIA_VALIDADA = "Hemorragia", COMPLICACIONES_VALIDADA = "Complicaciones del parto",
  MANEJO_ACTIVO_VALIDADO = "Manejo activo 3.er periodo",
  ACOMPANAMIENTO_VALIDADO = "Acompañamiento", ANESTESIA_VALIDADA = "Anestesia",
  PLACENTA_VALIDADA = "Placenta", LIGADURA_VALIDADA = "Ligadura tubárica",
  LIQ_AMNIOTICO_VALIDADO = "Líquido amniótico",
  NACIDO_VIVO_VALIDADO = "Nacido vivo", PESO_RN1_VALIDADO = "Peso RN1",
  EG_VALIDADA = "Edad gestacional", APGAR_1_RN1 = "Apgar 1 min (RN1)",
  APGAR_2_RN1 = "Apgar 5 min (RN1)", REANIMACION_VALIDADA = "Reanimación neonatal",
  PINZAMIENTO_OPORTUNO_VALIDADO = "Pinzamiento oportuno",
  APEGO_PRECOZ_VALIDADO = "Apego precoz", LACTANCIA_VALIDADA = "Lactancia 1.ª hora")
tp <- coalesce(a$TIPO_PARTO_VALIDADO, "Sin tipo")
tp[tp == "VAGINAL"] <- "VAGINAL (sin especificar)"
miss_by <- function(g, lev) {
  sapply(names(desenlaces), function(v) {
    sapply(lev, function(l) pct(mean(is.na(a[[v]][g %in% l]))))
  }) |> t() |> as.data.frame() |> rownames_to_column("var") |> as_tibble() |>
    mutate(Desenlace = desenlaces[var], .before = 1) |> select(-var)
}
R$t6a <- miss_by(tp, c("CESAREA", "VAGINAL EUTOCICO", "VAGINAL DISTOCICO")) |>
  mutate(`Global` = sapply(names(desenlaces), function(v) pct(mean(is.na(a[[v]])))))
R$t6b <- miss_by(a$PSICO_VALIDADA, c("SI", "NO"))
R$t6c <- miss_by(ANIO, 2018:2023)
names(R$t6c)[-1] <- as.character(2018:2023)
TX$apgar_na_2021 <- mean(is.na(a$APGAR_1_RN1[ANIO %in% 2021]))
TX$apgar_na_resto <- mean(is.na(a$APGAR_1_RN1[ANIO %in% c(2018:2020, 2022:2023)]))
TX$epi_no_ces <- sum(a$EPISIOTOMIA_VALIDADA %in% "NO" & tp == "CESAREA")
TX$n_ces <- sum(tp == "CESAREA")
TX$anest_na_ve <- mean(is.na(a$ANESTESIA_VALIDADA[tp == "VAGINAL EUTOCICO"]))
TX$epidural <- sum(a$ANESTESIA_VALIDADA %in% "EPIDURAL")
TX$manejo_si <- mean(a$MANEJO_ACTIVO_VALIDADO == "SI", na.rm = TRUE)
TX$uci <- sum(norm_txt(a$`A DONDE PASA`) %in% "UCI")

# =============================================================================
# 7. "VAGINAL DISTOCICO"
# =============================================================================
vag <- tp %in% c("VAGINAL EUTOCICO", "VAGINAL DISTOCICO")
trauma <- a$DESGARRO_VALIDADO %in% c("I", "II", "III", "IV") | a$EPISIOTOMIA_VALIDADA %in% "SI"
proc_txt <- norm_txt(paste(a$`PROCEDIM 1`, a$`PROCEDIM 2`, a$`OTRO PROCEDIMIENTO`))
inst <- any_code("O81") | any_code("O84") | grepl("FORCEP|VENTOSA|VACUUM", proc_txt) |
  grepl("FORCEP|VENTOSA|VACUUM", txt_all)
ind <- list(
  "Desgarro I–IV" = a$DESGARRO_VALIDADO %in% c("I", "II", "III", "IV"),
  "Episiotomía" = a$EPISIOTOMIA_VALIDADA %in% "SI",
  "Desgarro o episiotomía" = trauma,
  "CIE O70 (desgarro perineal)" = any_code("O70"),
  "CIE O80 (parto único espontáneo)" = any_code("O80"),
  "CIE O81/O84 o fórceps/ventosa en texto" = inst,
  "CIE O83 (otro parto asistido)" = any_code("O83"),
  "CIE O72 (hemorragia posparto)" = any_code("O72"),
  "CIE O62–O66 (distocia/anormalidad del trabajo de parto)" =
    any_code("O62") | any_code("O63") | any_code("O64") | any_code("O65") | any_code("O66"),
  "Anestesia LOCAL" = a$ANESTESIA_VALIDADA %in% "LOCAL",
  "Cesárea previa (O34.2/O75.7)" = CES_PREVIA)
R$t7a <- tibble(Indicador = names(ind),
                `Vaginal eutócico` = sapply(ind, function(x) np(sum(x[tp == "VAGINAL EUTOCICO"]), sum(tp == "VAGINAL EUTOCICO"))),
                `Vaginal distócico` = sapply(ind, function(x) np(sum(x[tp == "VAGINAL DISTOCICO"]), sum(tp == "VAGINAL DISTOCICO"))))
R$t7b <- tibble(Año = ANIO, tp, trauma) |> filter(vag, !is.na(Año)) |>
  group_by(Año) |>
  summarise(`Distócico / vaginales (%)` = pct(mean(tp == "VAGINAL DISTOCICO")),
            `Trauma perineal en distócico (%)` = pct(mean(trauma[tp == "VAGINAL DISTOCICO"])),
            `Trauma perineal en eutócico (%)` = pct(mean(trauma[tp == "VAGINAL EUTOCICO"])))
# Concordancia global distócico ~ trauma perineal
tt <- table(vd = tp[vag] == "VAGINAL DISTOCICO", tr = trauma[vag])
TX$vd_sens <- tt["TRUE", "TRUE"] / sum(tt[, "TRUE"])
TX$vd_ppv  <- tt["TRUE", "TRUE"] / sum(tt["TRUE", ])
TX$vd_conc <- sum(diag(tt)) / sum(tt)
TX$obito_lbl <- sum(grepl("^OBITO FETAL /", a$`TIPO PARTO`))
TX$obito_lbl_2018_19 <- sum(grepl("^OBITO FETAL /", a$`TIPO PARTO`) & ANIO %in% 2018:2019)
TX$nv_no <- sum(a$NACIDO_VIVO_VALIDADO %in% "NO")

# =============================================================================
# 8. Plausibilidad
# =============================================================================
eg <- a$EG_VALIDADA; peso <- a$PESO_RN1_VALIDADO
egw <- floor(eg)
ref <- tibble(egw, peso) |> filter(!is.na(egw), !is.na(peso)) |> group_by(egw) |>
  summarise(n = n(), med = median(peso), mad = mad(peso))
z <- tibble(egw, peso) |> left_join(ref, by = "egw") |>
  mutate(z = ifelse(n >= 30, (peso - med) / mad, NA)) |> pull(z)
ap1 <- a$APGAR_1_RN1; ap5 <- a$APGAR_2_RN1
edad <- EDAD_AL_PARTO   # edad al parto recalculada (ver sección 3)
R$t8 <- tribble(
  ~Dominio, ~Chequeo, ~n,
  "EG", "EG_VALIDADA < 20 semanas", sum(eg < 20, na.rm = TRUE),
  "EG", "EG_VALIDADA > 44 semanas", sum(eg > 44, na.rm = TRUE),
  "EG", "EG_VALIDADA faltante", sum(is.na(eg)),
  "EG", "EG_ESTADO = FORMATO_INVALIDO", sum(a$EG_ESTADO == "FORMATO_INVALIDO"),
  "EG", "EG con decimal > .6 (no compatible con semanas.días)",
    sum(round((eg - floor(eg)) * 10) > 6, na.rm = TRUE),
  "Peso", "Peso RN1 < 500 g", sum(peso < 500, na.rm = TRUE),
  "Peso", "Peso RN1 > 5500 g", sum(peso > 5500, na.rm = TRUE),
  "Peso", "|z robusto peso para semana de EG| > 4 (semanas con n ≥ 30)", sum(abs(z) > 4, na.rm = TRUE),
  "Peso", "Peso ≥ 4000 g con EG < 34 semanas", sum(peso >= 4000 & eg < 34, na.rm = TRUE),
  "Peso", "Peso < 1500 g con EG ≥ 37 semanas", sum(peso < 1500 & eg >= 37, na.rm = TRUE),
  "Peso", "TALLA_REVISAR = TRUE (marcado en limpieza previa)", sum(a$TALLA_REVISAR),
  "Apgar", "Apgar fuera de 0–10", sum(ap1 > 10 | ap1 < 0 | ap5 > 10 | ap5 < 0, na.rm = TRUE),
  "Apgar", "Apgar 5 min < Apgar 1 min", sum(ap5 < ap1, na.rm = TRUE),
  "Apgar", "Apgar 1 min = 0 en nacido vivo", sum(ap1 == 0 & a$NACIDO_VIVO_VALIDADO %in% "SI", na.rm = TRUE),
  "Apgar", "Apgar 1 min > 0 en nacido muerto", sum(ap1 > 0 & a$NACIDO_VIVO_VALIDADO %in% "NO", na.rm = TRUE),
  "Apgar", "Apgar faltante", sum(is.na(ap1)),
  "Edad", "Edad al parto (recalculada) < 15 años", sum(edad < 15, na.rm = TRUE),
  "Edad", "Edad al parto (recalculada) > 45 años", sum(edad > 45, na.rm = TRUE),
  "Edad", "Edad al parto (recalculada) < 10 o > 55 años (FNM implausible)", sum(edad < 10 | edad > 55, na.rm = TRUE),
  "Edad", "Edad al parto no calculable (FNM o fecha faltante)", sum(is.na(edad)),
  "Edad", "EDAD_VALIDADA > 45 años (variable original, sesgada)", sum(a$EDAD_VALIDADA > 45, na.rm = TRUE)
) |> mutate(n = fmtn(n))

# =============================================================================
# 9. Registros excluidos (maestra vs analítica)
# =============================================================================
key <- function(d) do.call(paste, c(lapply(d, as.character), sep = "\u001f"))
km <- key(m); ka <- key(a[, names(m)])
cnt_a <- table(ka)
falt <- names(table(km))[table(km) > ifelse(is.na(cnt_a[names(table(km))]), 0,
                                            cnt_a[names(table(km))])]
idx_ex <- which(km %in% falt)
R$t9 <- m[idx_ex, ] |>
  transmute(`Fila maestra` = idx_ex, `FECHA EVENTO`, `TIPO PARTO`, ABORTO, EXCLUIR_ABORTO,
            PSICO_VALIDADA, SESIONES, `EG (sem)` = formatC(EG_VALIDADA, format = "f", digits = 1, decimal.mark = ","), `Peso RN1` = fmtn(PESO_RN1_VALIDADO),
            `Nacido vivo` = NACIDO_VIVO_VALIDADO, `CIE ingreso` = `CIE 10...12`,
            `CIE egreso` = `CIE 10...66`, `PROCEDIM 1`)
TX$n_ex <- length(idx_ex)
TX$n_ex_abort <- sum(m$EXCLUIR_ABORTO[idx_ex])
TX$n_ex_psicoNA <- sum(is.na(m$PSICO_VALIDADA[idx_ex]))
TX$legrado_ana <- sum(a$`TIPO PARTO` %in% "LEGRADO")
TX$aborto_ana <- table(a$ABORTO)

# =============================================================================
# 10. Comparabilidad del grupo NO
# =============================================================================
g <- a$PSICO_VALIDADA == "SI"
ref_de <- a_na(a$`REFERIDO DE`)
razon <- a_na(a$`RAZON REFERENCIA`)
riesgo <- a_na(a$`RIESGO...9`)
score <- suppressWarnings(as.numeric(a$`SCORE...10`))
ec <- a_na(a$`ESTADO CIVIL`); ec[ec == "ECUADOR"] <- NA
ins <- a_na(a$INSTRUCCION); ins[ins == "BACHILLER"] <- "SECUNDARIA"
afi <- a_na(a$AFILIACION)
gc <- a_na(a$`GRUPO CULTURAL`)
gc <- recode(gc, AFROECUATORIANO = "AFROECUATORIANA", BLANCO = "BLANCA", MULATO = "MULATA")
nac <- case_when(lugar %in% "VENEZUELA" ~ "VENEZUELA", lugar %in% "COLOMBIA" ~ "COLOMBIA",
                 is.na(lugar) ~ NA_character_, TRUE ~ "ECUADOR/otra")
fila_smd <- function(var, nivel, x) {
  tibble(Variable = var, Nivel = as.character(nivel),
         `PSICO = SI` = np(sum(x[g], na.rm = TRUE), sum(!is.na(x[g]))),
         `PSICO = NO` = np(sum(x[!g], na.rm = TRUE), sum(!is.na(x[!g]))),
         SMD = smd_bin(x, g),
         `Faltante SI/NO (%)` = sprintf("%s / %s", pct(mean(is.na(x[g]))), pct(mean(is.na(x[!g])))))
}
fila_cont <- function(var, x) {
  tibble(Variable = var, Nivel = "media (DE)",
         `PSICO = SI` = gsub(".", ",", sprintf("%.1f (%.1f)", mean(x[g], na.rm = TRUE), sd(x[g], na.rm = TRUE)), fixed = TRUE),
         `PSICO = NO` = gsub(".", ",", sprintf("%.1f (%.1f)", mean(x[!g], na.rm = TRUE), sd(x[!g], na.rm = TRUE)), fixed = TRUE),
         SMD = smd_cont(x, g),
         `Faltante SI/NO (%)` = sprintf("%s / %s", pct(mean(is.na(x[g]))), pct(mean(is.na(x[!g])))))
}
fila_cat <- function(var, x) bind_rows(lapply(sort(unique(na.omit(x))), function(l)
  fila_smd(var, l, ifelse(is.na(x), NA, x == l))))
R$t10 <- bind_rows(
  fila_cont("Edad al parto (años, recalculada)", edad),
  fila_cont("EDAD_VALIDADA (original, edad a ~2024)", a$EDAD_VALIDADA),
  fila_cat("Instrucción", ins), fila_cat("Estado civil", ec),
  fila_cat("Afiliación", afi), fila_cat("Grupo cultural", gc),
  fila_cat("País/lugar de nacimiento", nac),
  fila_cont("Controles prenatales", ctrl),
  fila_smd("Controles prenatales", "0 controles", ctrl == 0),
  fila_smd("Controles prenatales", "<5 controles", ctrl < 5),
  fila_cat("Riesgo al ingreso", riesgo),
  fila_cont("Score al ingreso", score),
  fila_smd("Referida desde otra unidad", "Sí (unidad registrada)", !is.na(ref_de)),
  fila_smd("Razón de referencia registrada", "Sí", !is.na(razon)),
  fila_smd("Cesárea previa (O34.2/O75.7)", "Sí", CES_PREVIA),
  fila_cont("EG al parto (semanas)", eg),
  fila_smd("EG al parto", "<37 semanas", eg < 37),
  fila_cat("Año del parto (propuesto)", ANIO),
  fila_smd("Gemelar/múltiple", "Sí", tn %in% c("GEMELAR", "MULTIPLE"))
) |> mutate(SMD = formatC(SMD, format = "f", digits = 2, decimal.mark = ","))
TX$ref_de_n <- sum(!is.na(ref_de)); TX$razon_n <- sum(!is.na(razon))
TX$razon_numerica <- sum(grepl("^[0-9/ ]+$", razon))

# =============================================================================
# Tabla final de validez por desenlace (juicio del auditor, basado en lo anterior)
# =============================================================================
R$tfin <- tribble(
  ~Desenlace, ~Población, ~Dictamen, ~Motivo,
  "Cesárea", "Todas las mujeres", "VÁLIDO CON RESTRICCIÓN",
    "Sin paridad (no hay grupos de Robson). La cesárea previa es derivable (O34.2/O75.7) pero la nuliparidad, principal confusor, no se mide. Las cesáreas electivas pueden adelantar el parto y truncar sesiones (tiempo inmortal). Solo secundario, con ajuste por cesárea previa, restricción y valor E/QBA.",
  "Parto vaginal distócico", "Partos vaginales", "NO VÁLIDO",
    "La categoría coincide con el trauma perineal (desgarro o episiotomía), no con una distocia del trabajo de parto. Codificación inestable en 2020–2021. Instrumental (O81/O84) casi inexistente.",
  "Episiotomía", "Partos vaginales", "VÁLIDO CON RESTRICCIÓN",
    "Completitud > 99 %. Estimando condicional a parto vaginal (posexposición). La nuliparidad no medida es el confusor dominante. En cesárea está codificada como 'NO' y debe pasar a 'no aplicable'.",
  "Desgarro III–IV (OASIS)", "Partos vaginales", "VÁLIDO CON RESTRICCIÓN",
    "Completitud > 99 % en vaginales. Pocos eventos (~180): baja precisión. Estimando condicional. No hay paridad ni datos de instrumentación.",
  "Desgarro cualquier grado", "Partos vaginales", "VÁLIDO CON RESTRICCIÓN",
    "Completo, pero comparte definición con 'distócico'. Los grados I–II tienen alta variabilidad de registro. Exploratorio.",
  "Hemorragia posparto", "Todas", "VÁLIDO CON RESTRICCIÓN",
    "Faltante ~6 %. Sin volumen medido ni criterio estandarizado (dato clínico dicotómico). Puede validarse parcialmente con O72.",
  "Complicaciones del parto", "Todas", "NO VÁLIDO",
    "Compuesto heterogéneo en texto libre (COMPLICACION con >470 valores) y sin definición operativa.",
  "Posición no supina / vertical", "Partos vaginales", "VÁLIDO CON RESTRICCIÓN",
    "Indicador de proceso. Lo decide el proveedor; es condicional y posexposición. 'SEMISENTADA' domina (~93 %): poca variabilidad.",
  "Acompañamiento", "Todas", "VÁLIDO CON RESTRICCIÓN",
    "Indicador de proceso (mediador). Depende de la normativa institucional y de la vía del parto. Exploratorio.",
  "Analgesia/anestesia (epidural)", "Partos vaginales", "NO VÁLIDO",
    "La epidural es casi inexistente. El faltante en vaginal eutócico (~62 %) es ambiguo ('ninguna' frente a no registrado).",
  "Manejo activo del 3.er periodo", "Todas", "NO VÁLIDO",
    "Práctica protocolizada (~96 % SI). Es un indicador de calidad, no un desenlace de la intervención.",
  "Apego precoz / lactancia 1.ª hora / pinzamiento oportuno", "Nacidos vivos", "VÁLIDO CON RESTRICCIÓN",
    "Completitud ~97–99 %. Indicadores de proceso mediados por la vía del parto (estimando total frente a controlado por vía). Exploratorios.",
  "Apgar 5 min < 7", "Nacidos vivos (base neonatal larga)", "VÁLIDO CON RESTRICCIÓN",
    "Faltante estructural en 2021 (~100 %) y ~16 % global. Análisis 2018–2020 y 2022–2023, o año como estrato. Evento raro.",
  "Reanimación neonatal", "Nacidos vivos", "VÁLIDO CON RESTRICCIÓN",
    "Faltante ~7 % y definición no estandarizada. Exploratorio.",
  "Prematuridad (< 37 sem) / bajo peso", "Todas / RN", "NO VÁLIDO",
    "Sesgo de tiempo inmortal estructural: la exposición (sesiones) se acumula con la EG y el parto pretérmino trunca la oportunidad de asistir. Sin fechas de sesiones no puede modelarse como exposición dependiente del tiempo.",
  "Óbito fetal / nacido muerto", "Todos los nacimientos", "NO VÁLIDO",
    "Muy pocos eventos. Mismo sesgo de tiempo inmortal. La etiqueta 'OBITO FETAL /' de TIPO PARTO es un artefacto de formulario 2018–2019.",
  "Ingreso materno a UCI", "Todas", "VÁLIDO CON RESTRICCIÓN",
    "Desenlace duro y bien registrado (A DONDE PASA), pero raro (~250). Confusión por riesgo previo y por indicación. Exploratorio."
)

# Plan pendiente de aprobación: QBA y Bayes (solicitado; no ejecutado en Fase 1)
R$tplan <- tribble(
  ~Componente, ~Especificación, ~Estado,
  "QBA probabilístico de nuliparidad no medida",
    "Monte Carlo ≥ 10 000 iteraciones (episensr no instalado; simulación propia o instalar episensr). Distribuciones para P(nulípara | PSICO=SI), P(nulípara | PSICO=NO) y RP nuliparidad→desenlace, tomadas de fuentes citables. Reporte: RP corregida (mediana, IC 95 % de simulación con error aleatorio y sistemático).",
    "Pendiente. Fuentes para los parámetros: [FALTA]. Se buscarán en PubMed y no se inventarán.",
  "Bayes (brms) — solo sensibilidad del desenlace primario",
    "Poisson log-link (equivalente a RP), prior escéptico normal(0, 0,35) sobre log(RP); priors débilmente informativos para covariables (especificar). Reporte: R-hat, ESS (bulk/tail), posterior predictive check, P(RP < 0,90).",
    "Pendiente de aprobación de Fase 1 y de la elección del desenlace primario. brms, cmdstanr, posterior y bayesplot están instalados."
)

# =============================================================================
# Derivados de auditoría -> bases_derivadas/
# =============================================================================
deriv <- tibble(
  ROW_ID = a$ROW_ID,
  FECHA_EVENTO_PARSEADA = f_ev, FECHA_NAC_RN_PARSEADA = f_nac,
  FECHA_EGRESO_PARSEADA = f_egr, FECHA_NAC_MADRE_PARSEADA = f_fnm,
  PROP_FECHA_PARTO = prop_fecha, PROP_FECHA_FUENTE = prop_fuente, PROP_ANIO = ANIO,
  EDAD_AL_PARTO = EDAD_AL_PARTO,
  FECHA_PARTO_AMBIGUA_DM = !is.na(prop_fecha) & as.integer(format(prop_fecha, "%d")) <= 12,
  PSEUDO_ID = PSEUDO_ID, PSEUDO_ID_N = ifelse(is.na(PSEUDO_ID), NA,
                                              as.integer(pid_tab[PSEUDO_ID])),
  CESAREA_PREVIA = CES_PREVIA,
  VAG_TRAUMA_PERINEAL = trauma,
  FLAG_EG_FUERA_20_44 = eg < 20 | eg > 44,
  FLAG_PESO_Z4 = abs(z) > 4,
  FLAG_PSICO_SI_0CTRL = a$PSICO_VALIDADA == "SI" & ctrl %in% 0,
  FLAG_SESIONES_7_9 = ses >= 7
)
f_der <- "bases_derivadas/AUDITORIA_DERIVADAS_FASE1.rds"
saveRDS(deriv, f_der)
log_txt <- c(
  sprintf("## %s — 01_auditoria.R", format(Sys.time(), "%Y-%m-%d %H:%M")),
  sprintf("- Fuente analítica: %s (MD5 %s), sin modificar.", F_ANA, md5_ini[[1]]),
  sprintf("- Fuente maestra: %s (MD5 %s), sin modificar.", F_MAE, md5_ini[[2]]),
  sprintf("- Creado %s (%d filas; clave ROW_ID = orden de fila de la base analítica).", f_der, nrow(deriv)),
  "- Columnas: fechas parseadas (MM-DD-YY; '12-30-99' -> NA), PROP_FECHA_PARTO (PROPUESTA no aprobada:",
  "  FECHA NACIMIENTO RN > FECHA EVENTO > FECHA DE EGRESO, solo dentro de 2018–2023), EDAD_CALCULADA,",
  "  EDAD_AL_PARTO = floor((PROP_FECHA_PARTO − FNM)/365,25) porque EDAD_VALIDADA es la edad a ~2024,",
  "  FECHA_PARTO_AMBIGUA_DM (día ≤ 12: orden día/mes no verificable),",
  "  PSEUDO_ID (FNM válida, no 01-01, + lugar normalizado), CESAREA_PREVIA (O34.2|O75.7 en 4 campos CIE),",
  "  VAG_TRAUMA_PERINEAL, banderas de plausibilidad y de exposición.",
  "- No se modificó ningún valor de las bases fuente. No se imputaron fechas.", "")
cat(log_txt, file = "bases_derivadas/LOG_CAMBIOS.md", sep = "\n", append = TRUE)

# =============================================================================
# INFORME DOCX
# =============================================================================
ft <- function(df, cap, size = 8) {
  flextable(as.data.frame(df)) |> fontsize(size = size, part = "all") |>
    font(fontname = "Calibri", part = "all") |> bold(part = "header") |>
    bg(part = "header", bg = "#E7ECF2") |> padding(padding = 2, part = "all") |>
    set_caption(cap) |> autofit() |> fit_to_width(max_width = 6.7)
}
doc <- read_docx()
H1 <- function(x) doc <<- body_add_par(doc, x, style = "heading 1")
H2 <- function(x) doc <<- body_add_par(doc, x, style = "heading 2")
P  <- function(...) doc <<- body_add_par(doc, paste0(...), style = "Normal")
B  <- function(...) doc <<- body_add_par(doc, paste0("• ", ...), style = "Normal")
TB <- function(df, cap, size = 8) { doc <<- body_add_flextable(doc, ft(df, cap, size)); P("") }

doc <- body_add_par(doc, "Auditoría de datos — Cohorte de psicoprofilaxis obstétrica, Hospital General Docente de Calderón (HGDC) 2018–2023", style = "heading 1")
P("Fase 1 (auditoría previa al análisis inferencial). Generado por scripts/01_auditoria.R el ",
  format(Sys.Date(), "%d/%m/%Y"), ". No se ejecutó ningún modelo inferencial. Todas las cifras se ",
  "calculan en el script a partir de bases_limpias/ (solo lectura; el MD5 coincide antes y después).")

H1("0. Verificaciones de integridad")
TB(R$t0, "Tabla 0. Verificaciones básicas")

H1("1. Unidad de análisis y nacimientos múltiples")
P("Cada fila es un evento obstétrico (un parto o una cesárea) con datos maternos y, en columnas, ",
  "los datos del recién nacido. No existe identificador de evento, de madre ni de historia clínica; ",
  "se creó ROW_ID (orden de fila) como clave técnica en bases_derivadas/.")
P(sprintf("Hay %s eventos codificados como GEMELAR/MULTIPLE en TIPO_NACIMIENTO_VALIDADO. De ellos, solo %s tienen PESO_RN2 y aún menos tienen sexo, talla o Apgar del RN2. Ningún evento ÚNICO tiene datos de RN2 (n = %d). Además, %s filas tienen valores no interpretables ('0', 'SIN DATOS', '10:54'): esta variable 'validada' coincide con la cruda y no fue depurada.",
  fmtn(TX$n_gem), fmtn(TX$n_gem_peso2), TX$n_unico_rn2, fmtn(TX$n_tn_ambig)))
TB(R$t1a, "Tabla 1a. Almacenamiento de datos de RN1/RN2 según tipo de nacimiento")
TB(R$t1b, "Tabla 1b. Variables neonatales disponibles por recién nacido")
P("Propuesta de base neonatal larga (se construirá en 02_poblaciones.R tras aprobación): una fila por RN, ",
  "con EVENTO_ID (= ROW_ID), ORDEN_RN (1/2), PESO, SEXO, TALLA, APGAR1, APGAR5 y las variables del evento ",
  "(EG, tipo de parto, exposición, covariables). El RN2 se incluye solo si TIPO_NACIMIENTO_VALIDADO ∈ {GEMELAR, MULTIPLE} ",
  "y tiene al menos un dato propio. NACIDO_VIVO, reanimación, apego, lactancia y pinzamiento existen solo como campo del evento: ",
  "no se asignarán al RN2. Los desenlaces neonatales del RN2 se limitarán a peso, sexo, talla y Apgar, con errores estándar agrupados por EVENTO_ID. ",
  "Dado el bajo número de gemelares y su registro incompleto, se recomienda restringir el análisis neonatal principal a feto único.")

H1("2. Embarazos repetidos: pseudo-ID materno")
P(sprintf("El pseudo-ID se definió como fecha de nacimiento materna válida + lugar de nacimiento normalizado (mayúsculas, sin tildes). Se excluyeron: el relleno 12-30-99 (n = %s), las fechas no parseables (n = %s en total, incluido el relleno), el 01-01 como posible fecha por defecto (n = %s) y el lugar faltante o con valor de relleno (n = %s). Quedaron %s filas con pseudo-ID evaluable.",
  fmtn(TX$pid_fill), fmtn(TX$pid_fnm_inv), fmtn(TX$pid_0101), fmtn(TX$pid_lugar_na), fmtn(TX$pid_ok)))
TB(R$t2a, "Tabla 2a. Distribución de filas por pseudo-ID")
P(sprintf("Se observan %s pseudo-ID repetidos (%s filas) y %s pares. Bajo el supuesto de fecha de nacimiento uniforme dentro de cada celda lugar × año de nacimiento, se esperarían ≈ %s pares solo por coincidencia, sin que hubiera embarazos repetidos. La categoría 'ECUADOR' (n = %s) y 'PICHINCHA' (n = %s) concentran la mayoría de los registros, lo que hace al pseudo-ID muy poco específico.",
  fmtn(TX$pid_grupos_rep), fmtn(TX$pid_filas_rep), fmtn(TX$pares_obs),
  fmtn(round(TX$pares_esperados_azar)), fmtn(TX$lugar_ecuador), fmtn(TX$lugar_pichincha)))
TB(R$t2b, "Tabla 2b. Plausibilidad de los pares que comparten pseudo-ID")
TB(R$t2c, "Tabla 2c. Codificación del lugar de nacimiento por año (%): el cambio de 'provincia' a 'país' impide enlazar a la misma mujer entre años")
P(sprintf("Interpretación: de %s pares, %s ocurren el mismo día (en %s de ellos el peso del RN coincide, lo que sugiere un registro duplicado; el resto podrían ser gemelos registrados en dos filas o colisiones). %s tienen un intervalo biológicamente incompatible (< 168 días con cualquier lectura día/mes), %s son compatibles con cualquier lectura y %s quedan indeterminados por la ambigüedad de las fechas. La coherencia de la edad no discrimina, porque EDAD_VALIDADA deriva de la misma fecha de nacimiento materna. El pseudo-ID NO es plausible como identificador materno: el número de colisiones esperadas por azar es del mismo orden que los pares observados y el cambio de codificación del lugar produce falsos negativos. No se recomienda agrupar errores estándar por pseudo-ID. Se propone declarar como limitación la no independencia no verificable y, como sensibilidad, excluir los pares del mismo día y los incompatibles.",
  fmtn(TX$pares_tot), fmtn(TX$pares_mismo_dia), fmtn(TX$pares_mismo_dia_mismopeso),
  fmtn(TX$pares_incompat), fmtn(TX$pares_compat), fmtn(TX$pares_indet)))

H1("3. Fechas")
P(sprintf("Todas las fechas usan un único formato (MM-DD-YY) más valores de relleno: el primer componente nunca supera 12 (n = %d) y el segundo sí (n = %s), lo que indica que el formato nominal es mes-día. Además del formato hay valores de relleno ('12-30-99' = fecha cero de Excel, '0', NA). La mezcla real de formatos está oculta en las fechas ambiguas: hay día y mes invertidos (sección 3.1).",
  TX$fe_p1_gt12, fmtn(TX$fe_p2_gt12)))
TB(R$t3a, "Tabla 3a. Estado de parseo por variable de fecha")
TB(R$t3b, "Tabla 3b. Distribución por año de las fechas parseables")
TB(R$t3c, "Tabla 3c. Fechas imposibles e incoherencias")
P(sprintf("FECHA EVENTO solo es válida en %s filas (%s %%), con una pérdida masiva desde 2019. FECHA NACIMIENTO (del RN), que en un parto corresponde a la misma fecha del evento, es válida en > 99 %%; cuando ambas existen son idénticas en el %s %% (Tabla 3c). PROPUESTA (requiere tu aprobación; no es imputación sino sustitución de fuente documentada): definir FECHA_PARTO = FECHA NACIMIENTO; si falta, FECHA EVENTO; si falta, FECHA DE EGRESO, siempre dentro de 2018–2023. Así se obtiene fecha en %s filas (%s %%). En esta auditoría, el año proviene de esa propuesta.",
  fmtn(TX$fe_valid), pct(TX$fe_valid / nrow(a)), pct(TX$fe_fn_ident), fmtn(TX$prop_valid), pct(TX$prop_valid / nrow(a))))
TB(R$t3d, "Tabla 3d. Fuente de la fecha de parto propuesta")
H2("3.1 Intercambio día/mes en fechas ambiguas")
TB(R$t3e, "Tabla 3e. Componentes de las fechas: el orden día/mes no es verificable cuando ambos son ≤ 12")
TB(R$t3f, "Tabla 3f. Coherencia entre FECHA DE EGRESO y FECHA NACIMIENTO (filas con ambas fechas)")
P(sprintf("De %s filas con ambas fechas, %s solo son coherentes (egreso 0–42 días tras el nacimiento) si se intercambian día y mes en alguna de ellas. Las diferencias aparecen en múltiplos de ~30 días. Hay, por tanto, fechas con el día y el mes invertidos dentro de las fechas ambiguas (día ≤ 12, ~40 %%), y no es posible saber cuál de las dos fechas es la correcta en cada fila. Consecuencias: (i) el AÑO es fiable, porque el intercambio no lo altera; (ii) el mes, la estación, la duración de la estancia y los intervalos entre partos NO son fiables; (iii) la edad al parto puede tener un error de ±1 año. No se corrigió ninguna fecha. Solo se marca FECHA_PARTO_AMBIGUA_DM en bases_derivadas/. Quedan %s filas incoherentes con cualquier interpretación.",
  fmtn(TX$ambas), fmtn(TX$swap_n), fmtn(TX$incoh_n)))
H2("3.2 La variable EDAD no es la edad al parto")
TB(R$t3g, "Tabla 3g. Concordancia de EDAD_VALIDADA con la edad calculada a distintas fechas de referencia")
TB(R$t3h, "Tabla 3h. Sesgo de EDAD_VALIDADA respecto de la edad al parto, por año")
P(sprintf("EDAD_VALIDADA coincide (±1 año) en el %s %% de los casos con la edad calculada al 31/12/2024, pero casi nunca con la edad al parto. Es decir, es la edad en la fecha de extracción del sistema, no la edad en el evento. Sobreestima la edad al parto en ~7 años en 2018 y ~2 años en 2023, lo que crea una correlación artificial edad–año y sesgaría cualquier ajuste por edad. HALLAZGO CRÍTICO. Propuesta: usar EDAD_AL_PARTO = floor((FECHA_PARTO − FECHA NACIMI. MADRE)/365,25), calculable en %s filas, guardada en bases_derivadas/. Las cifras de edad de este informe usan EDAD_AL_PARTO.",
  pct(TX$edad_match_2024), fmtn(TX$edad_calc_n)))

H1("4. Paridad y cesárea previa")
P("Ninguna de las dos bases contiene variables de gestas, partos, abortos, cesáreas previas ni hijos vivos. ",
  "Se revisaron los cuatro campos CIE-10 (CIE 10...12, ...14, ...66, ...68) y los textos de diagnóstico, observaciones y complicación.")
TB(R$t4a, "Tabla 4a. Códigos CIE-10 relacionados con paridad o cesárea previa (filas con el código)")
TB(R$t4b, "Tabla 4b. Búsqueda textual de paridad en los diagnósticos")
P(sprintf("Cesárea previa: se derivó como O34.2 (cicatriz uterina por cirugía previa) u O75.7 (parto vaginal tras cesárea) en cualquiera de los cuatro campos CIE (n = %s). Es un indicador de sensibilidad desconocida: el código solo aparece cuando se registró como diagnóstico, por lo que su ausencia no excluye una cesárea previa.",
  fmtn(TX$ces_prev)))
TB(R$t4c, "Tabla 4c. Cesárea previa derivada por tipo de parto")
P("LIMITACIÓN CRÍTICA: no existe paridad. Los códigos Z35.4–Z35.6 ('primigesta muy joven', 'gran multiparidad') solo identifican subgrupos seleccionados y no sirven para clasificar a las mujeres como nulíparas o multíparas. No pueden construirse los grupos de Robson. La nuliparidad es probablemente un confusor fuerte: las primigestas acuden más a la psicoprofilaxis y tienen más cesárea, episiotomía y desgarros [FALTA: referencias verificadas]. Esta limitación motiva el QBA solicitado (sección 11).")

H1("5. Validez de la exposición")
TB(R$t5a, "Tabla 5a. Controles prenatales (CONTROLES_VALIDADO) × SESIONES de psicoprofilaxis", size = 7)
P(sprintf("PSICO = SI con 0 controles prenatales: %s mujeres (en el grupo NO: %s). Es incoherente si la psicoprofilaxis se brinda dentro del control prenatal, salvo que los controles se hayan hecho en otra unidad y no se registraran. Hay %s filas con más sesiones que controles y %s con más de 12 controles (valor 14 frecuente, posible código de relleno).",
  fmtn(TX$si_0ctrl), fmtn(TX$no_0ctrl), fmtn(TX$ses_gt_ctrl), fmtn(TX$ctrl_gt12)))
TB(R$t5b, sprintf("Tabla 5b. Registros con 7–9 sesiones (n = %d; fuera de un programa estándar de 6)", TX$ses_7_9))
P("Se concentran en 2021–2023; varios tienen 0 controles o un número de sesiones igual al de controles, lo que sugiere un error de transcripción entre ambos campos. Propuesta: tratarlos como '6+' en el análisis de dosis y excluirlos en la sensibilidad.")
TB(R$t5c, "Tabla 5c. Exposición según edad gestacional al parto")
P("No existe ninguna variable con la fecha, la edad gestacional o el momento de las sesiones. La temporalidad de la exposición respecto a eventos anteriores al parto (ingreso, riesgo, score) no es verificable. El gradiente de la Tabla 5c es compatible con un sesgo de tiempo inmortal: a menor EG al parto, menos oportunidad de completar sesiones.")

H1("6. Completitud de los desenlaces")
TB(R$t6a, "Tabla 6a. Porcentaje faltante (NA) por tipo de parto", size = 7)
TB(R$t6b, "Tabla 6b. Porcentaje faltante por exposición", size = 7)
TB(R$t6c, "Tabla 6c. Porcentaje faltante por año (fecha propuesta)", size = 7)
P("Faltantes estructurales (no aplicables) frente a faltantes reales:")
B("Desgarro y posición: 100 % NA en cesárea. Es estructural y correcto.")
B(sprintf("Episiotomía: en cesárea figura 'NO' (n = %s de %s), no NA. Es un no aplicable mal codificado y debe recodificarse como 'no aplicable' antes de cualquier análisis.", fmtn(TX$epi_no_ces), fmtn(TX$n_ces)))
B(sprintf("Anestesia: el NA en vaginal eutócico (%s %%) probablemente significa 'ninguna', pero no es verificable. La epidural es casi inexistente (n = %d).", pct(TX$anest_na_ve), TX$epidural))
B(sprintf("Apgar: faltante estructural por año, %s %% en 2021 frente a %s %% en el resto. Es un problema del sistema de registro, no del paciente.", pct(TX$apgar_na_2021), pct(TX$apgar_na_resto)))
B("Hemorragia, complicaciones, ligadura y reanimación: faltante real del 4–18 %, sin diferencias marcadas por exposición (Tabla 6b). El patrón por año debe revisarse antes de decidir entre caso completo e imputación.")

H1("7. ¿Qué codifica 'VAGINAL DISTOCICO'?")
TB(R$t7a, "Tabla 7a. Perfil del parto vaginal eutócico frente al distócico")
TB(R$t7b, "Tabla 7b. Estabilidad de la codificación por año")
P(sprintf("En los partos vaginales, 'distócico' coincide con la presencia de desgarro o episiotomía: concordancia global %s %%, sensibilidad %s %% y valor predictivo positivo %s %%. Los partos instrumentales (O81/O84, fórceps o ventosa) son prácticamente inexistentes y los códigos de distocia del trabajo de parto (O62–O66) no discriminan. La anestesia LOCAL (para la reparación perineal) se concentra en 'distócico'. Conclusión inferida (por confirmar con el servicio): 'VAGINAL DISTOCICO' codifica 'parto vaginal con trauma perineal o reparación', no una distocia. En 2020–2021 la regla se aplicó de forma inconsistente. NO debe usarse como desenlace; el trauma perineal se analizará con DESGARRO/EPISIOTOMÍA directamente.",
  pct(TX$vd_conc), pct(TX$vd_sens), pct(TX$vd_ppv)))
P(sprintf("Nota: la etiqueta cruda 'OBITO FETAL / …' de TIPO PARTO aparece en %s filas (%s en 2018–2019), frente a solo %s nacidos muertos en NACIDO_VIVO_VALIDADO. Es un artefacto de la lista desplegable del formulario y no indica óbito. La limpieza previa lo resolvió correctamente en TIPO_PARTO_VALIDADO.",
  fmtn(TX$obito_lbl), fmtn(TX$obito_lbl_2018_19), fmtn(TX$nv_no)))

H1("8. Plausibilidad")
TB(R$t8, "Tabla 8. Chequeos de plausibilidad (criterios internos; los umbrales de peso por EG usan la mediana y el MAD de la propia cohorte, no una curva de referencia)")
P("Recomendación: no eliminar registros en la auditoría. Las banderas se guardan en bases_derivadas/ para el análisis de sensibilidad. ",
  "Para un estándar de peso por EG y sexo se requiere una referencia externa [FALTA: elegir y citar la curva, p. ej. INTERGROWTH-21st, tras verificación].")

H1("9. Registros excluidos (maestra frente a analítica)")
P(sprintf("La diferencia entre las bases es de %d filas (no 6). Solo %d tienen EXCLUIR_ABORTO = TRUE. Las otras %d tienen PSICO_VALIDADA = NA en la maestra (partos a término con nacido vivo) y se excluyeron sin bandera documentada.",
  TX$n_ex, TX$n_ex_abort, TX$n_ex_psicoNA))
TB(R$t9, "Tabla 9. Registros presentes en la maestra y ausentes en la analítica", size = 7)
P("La revisión de discordancias individuales se conserva exclusivamente en el entorno autorizado.")

H1("10. Comparabilidad del grupo NO")
TB(R$t10, "Tabla 10. Características basales por exposición con diferencias estandarizadas (SMD; |SMD| > 0,10 se considera desequilibrio)", size = 7)
P("Resumen: el desequilibrio relevante (|SMD| > 0,10) se limita a los controles prenatales (más controles y menos mujeres con 0 controles en PSICO = SI), al año (más NO en 2018 y 2021, más SI en 2022–2023) y, marginalmente, a la EG al parto. Las variables sociodemográficas están equilibradas (|SMD| < 0,10). Esto no descarta la confusión por variables no medidas, en especial la paridad.")
P(sprintf("Referencia: REFERIDO DE tiene una unidad registrada en solo %s filas y RAZON REFERENCIA en %s (de las cuales %s son números, probablemente historias clínicas mal ubicadas). La referencia no es evaluable como confusor fiable. RIESGO y SCORE 'al ingreso' son de temporalidad dudosa (registrados en el ingreso al parto, después de la exposición) y no deben entrar como confusores en el modelo principal.",
  fmtn(TX$ref_de_n), fmtn(TX$razon_n), fmtn(TX$razon_numerica)))
P("Nota de recodificación (solo para esta tabla, sin modificar la base): mayúsculas y sin tildes; los sentinelas ('0', 'SIN DATOS', 'S/D', '#REF!') pasan a NA; BACHILLER pasa a SECUNDARIA; se unifican las formas de género del grupo cultural; 'ECUADOR' en estado civil pasa a NA.")

H1("11. Dictamen por desenlace")
TB(R$tfin, "Tabla 11. Validez del análisis por desenlace", size = 7)
H2("Plan de sensibilidad solicitado (no ejecutado; pendiente de aprobación)")
TB(R$tplan, "Tabla 12. QBA y análisis bayesiano", size = 7)

H1("12. Decisiones que requieren tu aprobación")
B("Adoptar FECHA_PARTO = FECHA NACIMIENTO > FECHA EVENTO > FECHA DE EGRESO (sustitución de fuente, no imputación) para el año y la tendencia temporal.")
B("Reemplazar EDAD_VALIDADA por EDAD_AL_PARTO (recalculada) en todos los análisis.")
B("Restringir el análisis temporal al año. No usar el mes, la estancia ni los intervalos, por el intercambio día/mes.")
B("Descartar el pseudo-ID como unidad de agrupamiento (es poco plausible) y declarar la no independencia como limitación.")
B("Recodificar episiotomía en cesárea como 'no aplicable'.")
B("Tratar 7–9 sesiones como '6+' y excluir en sensibilidad PSICO=SI con 0 controles.")
B("Restringir el análisis neonatal principal a feto único. Para Apgar, excluir 2021 o tratarlo como un estrato con faltante estructural.")
B("Confirmar con el servicio de estadística del Hospital General Docente de Calderón (HGDC) la definición de 'VAGINAL DISTOCICO' y de la exclusión de las 2 filas con PSICO_VALIDADA = NA.")
B("Fuentes citables para los parámetros del QBA de nuliparidad: [FALTA].")

md5_fin <- tools::md5sum(c(F_ANA, F_MAE))
stopifnot(identical(unname(md5_ini), unname(md5_fin)))
P(sprintf("Integridad: MD5 de las fuentes idéntico antes y después de la ejecución (%s; %s).",
          md5_fin[[1]], md5_fin[[2]]))

print(doc, target = "productos/AUDITORIA_PSICOPROFILAXIS.docx")
writeLines(capture.output(sessionInfo()), "productos/sessionInfo_01_auditoria.txt")
saveRDS(list(R = R, TX = TX), "bases_derivadas/AUDITORIA_TABLAS_FASE1.rds")
cat("OK: productos/AUDITORIA_PSICOPROFILAXIS.docx\n")
