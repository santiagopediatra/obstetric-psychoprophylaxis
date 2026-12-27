# =============================================================================
# 02_poblaciones.R — FASE 2: variables derivadas, poblaciones, estimandos y DAG
# Cohorte de psicoprofilaxis obstétrica Hospital General Docente de Calderón (HGDC) 2018–2023
# -----------------------------------------------------------------------------
# Decisiones de Fase 1 aprobadas (ver LOG_CAMBIOS.md):
#  - FECHA_PARTO = FECHA NACIMIENTO > FECHA EVENTO > FECHA DE EGRESO; solo año.
#  - Pseudo-ID descartado; se asume independencia (limitación).
#  - Episiotomía en cesárea = "no aplicable". 7–9 sesiones = "6+".
#  - Neonatal principal: feto único; Apgar excluye 2021 (sin imputar).
# No ejecuta modelos inferenciales.
# Productos: productos/FASE2_ESTIMANDOS.docx, productos/fase2_csv/*.csv,
#            productos/figuras/*.png (600 dpi) y *.tiff
# =============================================================================

suppressPackageStartupMessages({
  library(dplyr); library(tidyr); library(stringr); library(tibble); library(readr)
  library(ggplot2); library(dagitty); library(officer); library(flextable)
})
set.seed(20182)

F_ANA <- "bases_limpias/COHORTE_PSICOPROFILAXIS_2018_2023.rds"
F_MAE <- "bases_limpias/BASE_OBSTETRICA_LIMPIA_2018_2023.rds"
F_D1  <- "bases_derivadas/AUDITORIA_DERIVADAS_FASE1.rds"
DIR_CSV <- "productos/fase2_csv"; DIR_FIG <- "productos/figuras"
dir.create(DIR_CSV, recursive = TRUE, showWarnings = FALSE)
dir.create(DIR_FIG, recursive = TRUE, showWarnings = FALSE)

md5_ini <- tools::md5sum(c(F_ANA, F_MAE))
a  <- readRDS(F_ANA); m <- readRDS(F_MAE); d1 <- readRDS(F_D1)
stopifnot(nrow(a) == 23613, nrow(m) == 23621, nrow(d1) == nrow(a),
          identical(d1$ROW_ID, seq_len(nrow(a))))

pct  <- function(x, d = 1) formatC(100 * x, format = "f", digits = d, decimal.mark = ",")
fmtn <- function(x) formatC(round(x), format = "d", big.mark = ".", decimal.mark = ",")
dec  <- function(x, d = 2) formatC(x, format = "f", digits = d, decimal.mark = ",")
norm_txt <- function(x) iconv(toupper(trimws(x)), "UTF-8", "ASCII//TRANSLIT")
SENT <- c("", "0", "NA", "SD", "S/D", "SIN DATO", "SIN DATOS", "SE IGNORA", "#REF!", "N/A")
a_na <- function(x) { y <- norm_txt(x); y[y %in% SENT] <- NA; y }
CSV <- list(); R <- list(); TX <- list()

# =============================================================================
# 1. Edad materna al parto
# =============================================================================
fnm_raw <- a$`FECHA NACIMI. MADRE`
fnm_ok  <- !is.na(fnm_raw) & grepl("^\\d{2}-\\d{2}-\\d{2}$", fnm_raw) & fnm_raw != "12-30-99"
yy <- as.integer(substr(fnm_raw, 7, 8)); yy[!fnm_ok] <- NA
anio_fnm <- as.integer(format(d1$FECHA_NAC_MADRE_PARSEADA, "%Y"))
ANIO <- d1$PROP_ANIO
fecha_parto <- d1$PROP_FECHA_PARTO

# Verificación del siglo: %y asigna 00–68 -> 20xx y 69–99 -> 19xx; en Fase 1 se
# restaron 100 años cuando la madre "nacía" < 9 años antes del parto.
R$t1a <- tibble(`Dos dígitos (yy) en FECHA NACIMI. MADRE` = c("00–11", "12–17", "18–23", "24–68", "69–99", "No válida/relleno"),
                n = c(sum(yy %in% 0:11), sum(yy %in% 12:17), sum(yy %in% 18:23),
                      sum(yy %in% 24:68), sum(yy %in% 69:99), sum(is.na(yy))),
                `Año asignado tras el parseo` = c("2000–2011", "1912–1917 (corregido −100)",
                                                  "1918–1923 (corregido −100)", "1924–1968 (corregido −100)",
                                                  "1969–1999", "NA"))
fnm_igual_parto <- fnm_ok & !is.na(fecha_parto) &
  format(d1$FECHA_NAC_MADRE_PARSEADA, "%m-%d") == format(fecha_parto, "%m-%d") &
  yy == as.integer(format(fecha_parto, "%y"))
TX$fnm_igual_parto <- sum(fnm_igual_parto)
TX$fnm_pre1950 <- sum(anio_fnm < 1950, na.rm = TRUE)

EDAD_AL_PARTO <- d1$EDAD_AL_PARTO
EDAD_ALT <- a$EDAD_VALIDADA - (2024 - ANIO)
conc <- abs(EDAD_AL_PARTO - EDAD_ALT) <= 1
TX$conc_edad <- mean(conc, na.rm = TRUE)
TX$conc_n <- sum(!is.na(conc))
USAR_ALT <- TX$conc_edad < 0.95
EDAD_FINAL <- if (USAR_ALT) EDAD_ALT else EDAD_AL_PARTO
EDAD_FUENTE <- if (USAR_ALT) "EDAD_ALT" else "EDAD_AL_PARTO"
# Rango biológico: < 10 o > 55 años se considera implausible -> NA (no se imputa)
EDAD_IMPL <- !is.na(EDAD_FINAL) & (EDAD_FINAL < 10 | EDAD_FINAL > 55)
EDAD_FINAL[EDAD_IMPL] <- NA

desc_edad <- function(x) c(n = sum(!is.na(x)), media = mean(x, na.rm = TRUE),
                           DE = sd(x, na.rm = TRUE), min = min(x, na.rm = TRUE),
                           p50 = median(x, na.rm = TRUE), max = max(x, na.rm = TRUE),
                           `<12` = sum(x < 12, na.rm = TRUE), `>50` = sum(x > 50, na.rm = TRUE))
edad_raw <- rbind(EDAD_VALIDADA = desc_edad(a$EDAD_VALIDADA),
               EDAD_AL_PARTO = desc_edad(EDAD_AL_PARTO),
               EDAD_ALT = desc_edad(EDAD_ALT),
               EDAD_FINAL = desc_edad(EDAD_FINAL)) |>
  as.data.frame() |> rownames_to_column("Variable") |> as_tibble()
R$t1b <- edad_raw |>
  mutate(across(c(n, `<12`, `>50`), fmtn), across(c(media, DE), \(x) dec(x, 1)),
         across(c(min, p50, max), \(x) dec(x, 0)))
conc_anio <- tibble(Año = ANIO, conc) |> filter(!is.na(Año), !is.na(conc)) |>
  group_by(Año) |> summarise(N = n(), concordancia = mean(conc))
R$t1c <- conc_anio |> transmute(Año, N = fmtn(N), `Concordancia ±1 año (%)` = pct(concordancia))
CSV$edad_resumen <- edad_raw; CSV$edad_concordancia_anio <- conc_anio; CSV$edad_siglo <- R$t1a

# =============================================================================
# 2. Variables derivadas
# =============================================================================
tp  <- a$TIPO_PARTO_VALIDADO
tn  <- a$TIPO_NACIMIENTO_VALIDADO
ses <- as.integer(a$SESIONES)
cie_cols <- c("CIE 10...12", "CIE 10...14", "CIE 10...66", "CIE 10...68")
CIE <- sapply(cie_cols, function(v) toupper(gsub("[^A-Za-z0-9]", "", a[[v]])))
any_code <- function(pref) apply(CIE, 1, function(r) any(startsWith(r, pref), na.rm = TRUE))
stopifnot(identical(any_code("O342") | any_code("O757"), d1$CESAREA_PREVIA))

ins <- a_na(a$INSTRUCCION); ec <- a_na(a$`ESTADO CIVIL`); afi <- a_na(a$AFILIACION)
gc  <- a_na(a$`GRUPO CULTURAL`)
dat <- tibble(
  ROW_ID = seq_len(nrow(a)), ANIO, FECHA_PARTO = fecha_parto,
  EDAD_FINAL, EDAD_FUENTE, EDAD_AL_PARTO, EDAD_ALT, EDAD_IMPLAUSIBLE = EDAD_IMPL,
  PSICO = factor(a$PSICO_VALIDADA, levels = c("NO", "SI")),
  SESIONES = ses,
  SESIONES_CAT = factor(ifelse(ses >= 6, "6+", as.character(ses)),
                        levels = c("0", "1", "2", "3", "4", "5", "6+")),
  SESIONES_ATIPICAS_7_9 = ses >= 7,
  CESAREA_PREVIA = d1$CESAREA_PREVIA,
  INSTRUCCION_ORIG = ins, ESTADO_CIVIL_ORIG = ec, AFILIACION_ORIG = afi, GRUPO_CULTURAL_ORIG = gc,
  ANIO_F = factor(ANIO, levels = 2018:2023),
  ANIO_3 = factor(case_when(ANIO %in% 2018:2019 ~ "2018–2019", ANIO %in% 2020:2021 ~ "2020–2021",
                            ANIO %in% 2022:2023 ~ "2022–2023"), levels = c("2018–2019", "2020–2021", "2022–2023")),
  Z356 = any_code("Z356"),
  EG = a$EG_VALIDADA, EG_SEM = floor(a$EG_VALIDADA),
  CONTROLES = a$CONTROLES_VALIDADO,
  TIPO_NAC = tn, TIPO_PARTO = tp,
  NACIDO_VIVO = a$NACIDO_VIVO_VALIDADO,
  # --- desenlaces (NA = faltante; NA estructural indicado por la población)
  CESAREA = ifelse(is.na(tp), NA, as.integer(tp == "CESAREA")),
  VAGINAL = !is.na(tp) & tp %in% c("VAGINAL EUTOCICO", "VAGINAL DISTOCICO", "VAGINAL"),
  EPISIOTOMIA = case_when(tp %in% "CESAREA" ~ NA_integer_,       # no aplicable
                          a$EPISIOTOMIA_VALIDADA %in% "SI" ~ 1L,
                          a$EPISIOTOMIA_VALIDADA %in% "NO" ~ 0L),
  EPISIOTOMIA_NA_ESTRUCTURAL = tp %in% "CESAREA",
  OASIS = case_when(a$DESGARRO_VALIDADO %in% c("III", "IV") ~ 1L,
                    a$DESGARRO_VALIDADO %in% c("NO", "I", "II") ~ 0L),
  DESGARRO_CUALQUIERA = case_when(a$DESGARRO_VALIDADO %in% c("I", "II", "III", "IV") ~ 1L,
                                  a$DESGARRO_VALIDADO %in% "NO" ~ 0L),
  HEMORRAGIA = case_when(a$HEMORRAGIA_VALIDADA %in% "SI" ~ 1L, a$HEMORRAGIA_VALIDADA %in% "NO" ~ 0L),
  APEGO_PRECOZ = case_when(a$APEGO_PRECOZ_VALIDADO %in% "SI" ~ 1L, a$APEGO_PRECOZ_VALIDADO %in% "NO" ~ 0L),
  LACTANCIA_1H = case_when(a$LACTANCIA_VALIDADA %in% "SI" ~ 1L, a$LACTANCIA_VALIDADA %in% "NO" ~ 0L),
  PINZAMIENTO_OPORTUNO = case_when(a$PINZAMIENTO_OPORTUNO_VALIDADO %in% "SI" ~ 1L,
                                   a$PINZAMIENTO_OPORTUNO_VALIDADO %in% "NO" ~ 0L),
  REANIMACION = case_when(a$REANIMACION_VALIDADA %in% "SI" ~ 1L, a$REANIMACION_VALIDADA %in% "NO" ~ 0L),
  APGAR5_MENOR7 = ifelse(ANIO %in% 2021 | is.na(a$APGAR_2_RN1), NA, as.integer(a$APGAR_2_RN1 < 7)),
  UCI_MATERNA = case_when(norm_txt(a$`A DONDE PASA`) %in% "UCI" ~ 1L,
                          !is.na(a_na(a$`A DONDE PASA`)) ~ 0L),
  ACOMPANAMIENTO = case_when(a$ACOMPANAMIENTO_VALIDADO %in% "SI" ~ 1L,
                             a$ACOMPANAMIENTO_VALIDADO %in% "NO" ~ 0L),
  POSICION_NO_SUPINA = case_when(a$POSICION_PARTO_VALIDADA %in% "DE CUBITO SUPINO O LITO" ~ 0L,
                                 !is.na(a$POSICION_PARTO_VALIDADA) ~ 1L),
  # --- banderas Fase 1 para sensibilidad
  FLAG_PSICO_SI_0CTRL = d1$FLAG_PSICO_SI_0CTRL,
  FLAG_EG_FUERA_20_44 = d1$FLAG_EG_FUERA_20_44,
  FLAG_PESO_Z4 = d1$FLAG_PESO_Z4
)
TX$edad_impl <- sum(EDAD_IMPL)

# ---- Regla de agrupación (aprobada): categorías clínicamente definidas; se fusiona
# con la categoría clínicamente más próxima toda categoría con < 5 % de P0. La regla
# de < 10 eventos por categoría se verifica por desenlace en 04_modelos.R.
cat_inicial <- list(
  INSTRUCCION = c(NINGUNA = "Ninguna", PRIMARIA = "Primaria/básica", BASICA = "Primaria/básica",
                  SECUNDARIA = "Secundaria", BACHILLER = "Secundaria", SUPERIOR = "Superior"),
  ESTADO_CIVIL = c(CASADA = "Casada", "UNION LIBRE" = "Unión libre", SOLTERA = "Soltera",
                   DIVORCIADA = "Divorciada/viuda", VIUDA = "Divorciada/viuda"),
  AFILIACION = c("NO APORTA" = "Sin seguro", IESS = "Con seguro", ISSFA = "Con seguro", ISSPOL = "Con seguro"),
  GRUPO_CULTURAL = c(MESTIZO = "Mestiza", INDIGENA = "Indígena", AFROECUATORIANA = "Afroecuatoriana/mulata",
                     AFROECUATORIANO = "Afroecuatoriana/mulata", MULATA = "Afroecuatoriana/mulata",
                     MULATO = "Afroecuatoriana/mulata", BLANCA = "Otra", BLANCO = "Otra",
                     MONTUBIO = "Otra", OTRO = "Otra"))
# Fusiones clínicas preespecificadas (destino si la categoría queda < 5 %)
fusion <- list(
  INSTRUCCION = c("Ninguna" = "Ninguna/primaria/básica", "Primaria/básica" = "Ninguna/primaria/básica",
                  "Superior" = "Secundaria o más", "Secundaria" = "Secundaria o más"),
  ESTADO_CIVIL = c("Divorciada/viuda" = "Sin pareja (soltera/divorciada/viuda)",
                   "Soltera" = "Sin pareja (soltera/divorciada/viuda)",
                   "Unión libre" = "Con pareja (casada/unión libre)", "Casada" = "Con pareja (casada/unión libre)"),
  AFILIACION = c(),
  GRUPO_CULTURAL = c("Indígena" = "No mestiza", "Afroecuatoriana/mulata" = "No mestiza", "Otra" = "No mestiza"))
ref_lev <- c(INSTRUCCION = "Secundaria", ESTADO_CIVIL = "Soltera", AFILIACION = "Sin seguro",
             GRUPO_CULTURAL = "Mestiza")
regla_log <- list()
for (v in names(cat_inicial)) {
  x <- unname(cat_inicial[[v]][dat[[paste0(v, "_ORIG")]]])
  repeat {
    pr <- prop.table(table(x)); peq <- names(pr)[pr < 0.05]
    # una categoría pequeña solo se fusiona con su par clínico; si la fusión deja la
    # variable constante (binarias), se conserva y se declara la excepción
    peq <- peq[peq %in% names(fusion[[v]])]
    if (!length(peq)) break
    c1 <- peq[1]; dest <- fusion[[v]][[c1]]
    socios <- names(fusion[[v]])[fusion[[v]] == dest]
    regla_log[[length(regla_log) + 1]] <- tibble(Variable = v, `Categoría < 5 %` = c1,
      `Proporción en P0` = round(pr[[c1]], 4), `Fusionada en` = dest, `Con` = paste(setdiff(socios, c1), collapse = ", "))
    x[x %in% socios] <- dest
  }
  pr <- prop.table(table(x))
  if (any(pr < 0.05)) regla_log[[length(regla_log) + 1]] <- tibble(Variable = v,
    `Categoría < 5 %` = names(pr)[pr < 0.05], `Proporción en P0` = round(as.numeric(pr[pr < 0.05]), 4),
    `Fusionada en` = "No fusionada (variable binaria: fusionar la eliminaría)", Con = "")
  lev <- names(sort(table(x), decreasing = TRUE))
  r <- if (ref_lev[[v]] %in% lev) ref_lev[[v]] else lev[1]
  dat[[v]] <- factor(x, levels = c(r, setdiff(lev, r)))
}
CSV$regla_agrupacion <- bind_rows(regla_log)
R$t2c <- CSV$regla_agrupacion |> mutate(`% en P0` = pct(`Proporción en P0`), .keep = "unused")

# Tabla de definiciones
R$t2 <- tribble(
  ~Variable, ~Definición, ~Fuente,
  "EDAD_FINAL", sprintf("%s (por la regla de concordancia < 95 %%); < 10 o > 55 años -> NA", EDAD_FUENTE), "EDAD_VALIDADA, FECHA_PARTO",
  "PSICO", "SI = ≥ 1 sesión; NO = 0 sesiones (equivalencia verificada en Fase 1)", "PSICO_VALIDADA",
  "SESIONES_CAT", "0, 1, 2, 3, 4, 5, 6+ (7–9 recodificadas como 6+)", "SESIONES",
  "CESAREA_PREVIA", "O34.2 u O75.7 en cualquiera de los 4 campos CIE-10 (sensibilidad desconocida)", "CIE 10...12/14/66/68",
  "INSTRUCCION", paste(levels(dat$INSTRUCCION), collapse = " / "), "INSTRUCCION (regla < 5 %)",
  "ESTADO_CIVIL", paste(levels(dat$ESTADO_CIVIL), collapse = " / "), "ESTADO CIVIL (regla < 5 %)",
  "AFILIACION", paste(levels(dat$AFILIACION), collapse = " / "), "AFILIACION",
  "GRUPO_CULTURAL", paste(levels(dat$GRUPO_CULTURAL), collapse = " / "), "GRUPO CULTURAL (regla < 5 %)",
  "ANIO / ANIO_3", "Año de FECHA_PARTO (2018–2023), categórico; ANIO_3 = 2018–19 / 2020–21 / 2022–23 (OASIS)", "FECHA NACIMIENTO > EVENTO > EGRESO",
  "Z356", "Z35.6 (supervisión de primigesta muy joven) en cualquier campo CIE (subgrupo descriptivo)", "CIE 10...12/14/66/68",
  "EG_SEM", "Semanas completas de EG_VALIDADA", "EG_VALIDADA",
  "CESAREA", "TIPO_PARTO_VALIDADO = CESAREA (1) frente a vaginal (0)", "TIPO_PARTO_VALIDADO",
  "EPISIOTOMIA", "SI/NO en partos vaginales; no aplicable en cesárea", "EPISIOTOMIA_VALIDADA",
  "OASIS", "Desgarro grado III o IV (1) frente a NO/I/II (0)", "DESGARRO_VALIDADO",
  "HEMORRAGIA", "HEMORRAGIA_VALIDADA = SI (dato clínico dicotómico, sin volumen)", "HEMORRAGIA_VALIDADA",
  "APEGO_PRECOZ", "APEGO_PRECOZ_VALIDADO = SI", "APEGO_PRECOZ_VALIDADO",
  "APGAR5_MENOR7", "Apgar 5 min < 7 en RN1; 2021 excluido (faltante estructural)", "APGAR_2_RN1",
  "LACTANCIA_1H / PINZAMIENTO_OPORTUNO / REANIMACION", "SI frente a NO", "Variables *_VALIDADA",
  "UCI_MATERNA", "A DONDE PASA = UCI", "A DONDE PASA",
  "ACOMPANAMIENTO", "SI frente a NO", "ACOMPANAMIENTO_VALIDADO",
  "POSICION_NO_SUPINA", "Cualquier posición distinta de decúbito supino/litotomía", "POSICION_PARTO_VALIDADA"
)
R$t2b <- tibble(
  Variable = c("Instrucción", "Estado civil", "Afiliación", "Grupo cultural"),
  `Referencia` = c(levels(dat$INSTRUCCION)[1], levels(dat$ESTADO_CIVIL)[1], levels(dat$AFILIACION)[1], levels(dat$GRUPO_CULTURAL)[1]),
  `Niveles (n)` = sapply(list(dat$INSTRUCCION, dat$ESTADO_CIVIL, dat$AFILIACION, dat$GRUPO_CULTURAL),
                       function(x) paste(sprintf("%s: %s", levels(x), fmtn(table(x))), collapse = "; ")),
  `NA (n)` = sapply(list(dat$INSTRUCCION, dat$ESTADO_CIVIL, dat$AFILIACION, dat$GRUPO_CULTURAL),
                  function(x) fmtn(sum(is.na(x)))))
CSV$definiciones <- R$t2; CSV$categorias_covariables <- R$t2b

# =============================================================================
# 3. Poblaciones
# =============================================================================
dat <- dat |> mutate(
  P0 = TRUE,
  P1 = TIPO_NAC %in% "UNICO",
  P1T = P1 & !is.na(EG) & EG >= 37,
  P2 = P1T & !CESAREA_PREVIA,
  PV = P1T & VAGINAL,
  PN = P1T & NACIDO_VIVO %in% "SI",
  PRET = P1 & !is.na(EG) & EG < 37,                       # sensibilidad descriptiva
  # sensibilidad: incluir los 137 con tipo de nacimiento no registrado
  P1_S137 = (TIPO_NAC %in% "UNICO" | !TIPO_NAC %in% c("UNICO", "GEMELAR", "MULTIPLE")),
  P1T_S137 = P1_S137 & !is.na(EG) & EG >= 37,
  P2_S137 = P1T_S137 & !CESAREA_PREVIA,
  PV_S137 = P1T_S137 & VAGINAL,
  PN_S137 = P1T_S137 & NACIDO_VIVO %in% "SI"
)
n_mae <- nrow(m)
ex_abort <- sum(m$EXCLUIR_ABORTO); ex_psna <- sum(is.na(m$PSICO_VALIDADA) & !m$EXCLUIR_ABORTO)
stopifnot(n_mae - ex_abort - ex_psna == nrow(a))
fl <- list(
  maestra = n_mae, ex_abort = ex_abort, ex_psna = ex_psna, P0 = nrow(dat),
  ex_gem = sum(dat$TIPO_NAC %in% c("GEMELAR", "MULTIPLE")),
  ex_tn  = sum(!dat$TIPO_NAC %in% c("UNICO", "GEMELAR", "MULTIPLE")),
  P1 = sum(dat$P1),
  ex_eg_na = sum(dat$P1 & is.na(dat$EG)),
  ex_pret  = sum(dat$PRET),
  P1T = sum(dat$P1T),
  ex_cprev = sum(dat$P1T & dat$CESAREA_PREVIA),
  P2 = sum(dat$P2),
  ex_ces_pv = sum(dat$P1T & dat$TIPO_PARTO %in% "CESAREA"),
  ex_tp_na  = sum(dat$P1T & is.na(dat$TIPO_PARTO)),
  PV = sum(dat$PV),
  ex_nm = sum(dat$P1T & dat$NACIDO_VIVO %in% "NO"),
  ex_nv_na = sum(dat$P1T & is.na(dat$NACIDO_VIVO)),
  PN = sum(dat$PN)
)
stopifnot(fl$P0 - fl$ex_gem - fl$ex_tn == fl$P1,
          fl$P1 - fl$ex_eg_na - fl$ex_pret == fl$P1T,
          fl$P1T - fl$ex_cprev == fl$P2,
          fl$P1T - fl$ex_ces_pv - fl$ex_tp_na == fl$PV,
          fl$P1T - fl$ex_nm - fl$ex_nv_na == fl$PN)
pop_psico <- function(p) sprintf("SI %s / NO %s", fmtn(sum(dat[[p]] & dat$PSICO == "SI")),
                                 fmtn(sum(dat[[p]] & dat$PSICO == "NO")))
R$t3 <- tribble(
  ~Paso, ~N, ~Exclusión, ~`n excluidos`,
  "Base maestra", fl$maestra, "", NA,
  "", NA, "Aborto/legrado (EXCLUIR_ABORTO)", fl$ex_abort,
  "", NA, "PSICO_VALIDADA = NA (sin bandera documentada)", fl$ex_psna,
  "P0 · Cohorte total", fl$P0, "", NA,
  "", NA, "Gemelar/múltiple", fl$ex_gem,
  "", NA, "Tipo de nacimiento no registrado (incluidos en sensibilidad)", fl$ex_tn,
  "P1 · Feto único", fl$P1, "", NA,
  "", NA, "EG faltante", fl$ex_eg_na,
  "", NA, "EG < 37 semanas (sensibilidad descriptiva)", fl$ex_pret,
  "P1T · Feto único ≥ 37 semanas (hemorragia)", fl$P1T, "", NA,
  "P2 · P1T sin cesárea previa (primario)", fl$P2, "Desde P1T: cesárea previa (O34.2/O75.7)", fl$ex_cprev,
  "PV · Partos vaginales de P1T", fl$PV, "Desde P1T: cesárea / tipo de parto NA", fl$ex_ces_pv + fl$ex_tp_na,
  "PN · RN vivos de P1T", fl$PN, "Desde P1T: nacido muerto / NA", fl$ex_nm + fl$ex_nv_na
) |> mutate(`Exposición (SI/NO)` = c(NA, NA, NA, pop_psico("P0"), NA, NA, pop_psico("P1"),
                                     NA, NA, pop_psico("P1T"), pop_psico("P2"), pop_psico("PV"), pop_psico("PN")))
CSV$flujo <- R$t3
R$t3 <- R$t3 |> mutate(N = ifelse(is.na(N), "", fmtn(N)),
                       `n excluidos` = ifelse(is.na(`n excluidos`), "", fmtn(`n excluidos`)),
                       `Exposición (SI/NO)` = coalesce(`Exposición (SI/NO)`, ""))

# ---- Figura 1: diagrama de flujo --------------------------------------------
box <- function(x, y, lab, w = 3.4, h = 0.75, fill = "#FFFFFF", bold = FALSE)
  tibble(x, y, lab, w, h, fill, bold)
B <- bind_rows(
  box(0, 10, sprintf("Base maestra 2018–2023\nHospital General Docente de Calderón (HGDC)\nN = %s eventos obstétricos", fmtn(fl$maestra)), w = 3.8, h = 0.95),
  box(4.4, 9, sprintf("Excluidos (n = %s)\n• Aborto/legrado: %s\n• PSICO_VALIDADA = NA: %s",
                      fmtn(fl$ex_abort + fl$ex_psna), fmtn(fl$ex_abort), fmtn(fl$ex_psna)), w = 3.8, h = 0.95, fill = "#F4F4F4"),
  box(0, 8, sprintf("P0 · Cohorte total\nN = %s (SI %s / NO %s)", fmtn(fl$P0),
                    fmtn(sum(dat$PSICO == "SI")), fmtn(sum(dat$PSICO == "NO"))), w = 3.8, fill = "#E7ECF2"),
  box(4.4, 7, sprintf("Excluidos (n = %s)\n• Gemelar/múltiple: %s\n• Tipo de nacimiento no registrado: %s*",
                      fmtn(fl$ex_gem + fl$ex_tn), fmtn(fl$ex_gem), fmtn(fl$ex_tn)), w = 3.8, h = 0.95, fill = "#F4F4F4"),
  box(0, 6, sprintf("P1 · Feto único\nN = %s", fmtn(fl$P1)), w = 3.8, fill = "#E7ECF2"),
  box(4.4, 5, sprintf("Excluidos (n = %s)\n• EG faltante: %s\n• EG < 37 semanas: %s**",
                      fmtn(fl$ex_eg_na + fl$ex_pret), fmtn(fl$ex_eg_na), fmtn(fl$ex_pret)), w = 3.8, h = 0.95, fill = "#F4F4F4"),
  box(0, 4, sprintf("P1T · Feto único ≥ 37 semanas\nN = %s (SI %s / NO %s)\nHemorragia posparto", fmtn(fl$P1T),
                    fmtn(sum(dat$P1T & dat$PSICO == "SI")), fmtn(sum(dat$P1T & dat$PSICO == "NO"))),
      w = 3.8, h = 0.95, fill = "#E7ECF2"),
  box(-4.4, 1.7, sprintf("PV · Partos vaginales\nN = %s (SI %s / NO %s)\nExcl.: cesárea %s; tipo NA %s\nEpisiotomía; OASIS (expl.)",
                         fmtn(fl$PV), fmtn(sum(dat$PV & dat$PSICO == "SI")), fmtn(sum(dat$PV & dat$PSICO == "NO")),
                         fmtn(fl$ex_ces_pv), fmtn(fl$ex_tp_na)), w = 3.8, h = 1.25, fill = "#E7ECF2"),
  box(0, 1.7, sprintf("P2 · Población primaria\nN = %s (SI %s / NO %s)\nExcl.: cesárea previa %s\nCesárea",
                      fmtn(fl$P2), fmtn(sum(dat$P2 & dat$PSICO == "SI")), fmtn(sum(dat$P2 & dat$PSICO == "NO")),
                      fmtn(fl$ex_cprev)), w = 3.8, h = 1.25, fill = "#D6E4F0", bold = TRUE),
  box(4.4, 1.7, sprintf("PN · RN vivos\nN = %s (SI %s / NO %s)\nExcl.: nacido muerto %s; NA %s\nApego precoz; neonatales",
                        fmtn(fl$PN), fmtn(sum(dat$PN & dat$PSICO == "SI")), fmtn(sum(dat$PN & dat$PSICO == "NO")),
                        fmtn(fl$ex_nm), fmtn(fl$ex_nv_na)), w = 3.8, h = 1.25, fill = "#E7ECF2")
)
g_flujo <- ggplot() +
  geom_segment(aes(x = 0, y = c(10 - .475, 8 - .375, 6 - .375), xend = 0, yend = c(8 + .375, 6 + .375, 4 + .475)),
               arrow = arrow(length = unit(2, "mm"), type = "closed"), linewidth = .4) +
  geom_segment(aes(x = 0, y = c(9, 7, 5), xend = 4.4 - 1.9, yend = c(9, 7, 5)),
               arrow = arrow(length = unit(2, "mm"), type = "closed"), linewidth = .4) +
  geom_segment(aes(x = 0, y = 4 - .475, xend = 0, yend = 3.0), linewidth = .4) +
  geom_segment(aes(x = -4.4, y = 3.0, xend = 4.4, yend = 3.0), linewidth = .4) +
  geom_segment(aes(x = c(-4.4, 0, 4.4), y = 3.0, xend = c(-4.4, 0, 4.4), yend = 1.7 + .625),
               arrow = arrow(length = unit(2, "mm"), type = "closed"), linewidth = .4) +
  geom_rect(data = B, aes(xmin = x - w / 2, xmax = x + w / 2, ymin = y - h / 2, ymax = y + h / 2, fill = I(fill)),
            colour = "grey25", linewidth = .35) +
  geom_text(data = B, aes(x, y, label = lab, fontface = ifelse(bold, "bold", "plain")), size = 2.5, lineheight = .95) +
  annotate("text", x = -6.4, y = 0.62, hjust = 0, size = 2.2, lineheight = .95,
           label = "* Incluidos en una sensibilidad.  ** Sensibilidad descriptiva (pretérmino).") +
  coord_cartesian(xlim = c(-6.5, 6.5), ylim = c(0.45, 10.5), expand = FALSE) +
  theme_void()
save_fig <- function(p, nombre, w, h) {
  ggsave(file.path(DIR_FIG, paste0(nombre, ".png")), p, width = w, height = h, dpi = 600, bg = "white")
  ggsave(file.path(DIR_FIG, paste0(nombre, ".tiff")), p, width = w, height = h, dpi = 600,
         bg = "white", device = "tiff", compression = "lzw")
}
save_fig(g_flujo, "Figura1_flujo", 8, 6.6)

# =============================================================================
# 4. Estimandos, conjuntos de ajuste y denominadores
# =============================================================================
# Conjuntos de ajuste aprobados (derivados del DAG; sin EG por ser consecuencia
# del momento del parto: Wilcox et al. 2011, doi:10.1093/aje/kwr230)
AJUSTE <- list(
  P2      = c("rcs(EDAD_FINAL, 3)", "INSTRUCCION", "ESTADO_CIVIL", "AFILIACION", "GRUPO_CULTURAL", "ANIO_F"),
  OTROS   = c("rcs(EDAD_FINAL, 3)", "INSTRUCCION", "ESTADO_CIVIL", "AFILIACION", "GRUPO_CULTURAL", "ANIO_F", "CESAREA_PREVIA"),
  OASIS_R = c("EDAD_FINAL", "INSTRUCCION", "ANIO_3", "CESAREA_PREVIA"))
n_par <- function(set) 1 + sum(sapply(set, function(v) {
  if (grepl("^rcs\\(", v)) return(2)
  x <- dat[[v]]; if (is.factor(x)) nlevels(x) - 1 else 1 }))
vars_de <- function(set) unique(sub("^rcs\\((\\w+),.*$", "\\1", set))
est <- tribble(
  ~Desenlace, ~var, ~pob, ~Jerarquía, ~Tipo, ~ajuste,
  "Cesárea", "CESAREA", "P2", "Primario", "Total (en P2)", "P2",
  "Episiotomía", "EPISIOTOMIA", "PV", "Secundario 1", "Condicional a parto vaginal", "OTROS",
  "Hemorragia posparto", "HEMORRAGIA", "P1T", "Secundario 2", "Total", "OTROS",
  "Apego precoz", "APEGO_PRECOZ", "PN", "Secundario 3", "Total (no condicionado a la vía)", "OTROS",
  "Desgarro III–IV (OASIS)", "OASIS", "PV", "Exploratorio", "Condicional a parto vaginal", "OASIS_R",
  "Desgarro cualquier grado", "DESGARRO_CUALQUIERA", "PV", "Exploratorio", "Condicional a parto vaginal", "OTROS",
  "Posición no supina", "POSICION_NO_SUPINA", "PV", "Exploratorio", "Condicional (proceso)", "OTROS",
  "Acompañamiento", "ACOMPANAMIENTO", "P1T", "Exploratorio", "Total (proceso)", "OTROS",
  "Lactancia en la 1.ª hora", "LACTANCIA_1H", "PN", "Exploratorio", "Total (proceso)", "OTROS",
  "Pinzamiento oportuno", "PINZAMIENTO_OPORTUNO", "PN", "Exploratorio", "Total (proceso)", "OTROS",
  "Reanimación neonatal", "REANIMACION", "PN", "Exploratorio", "Total", "OTROS",
  "Apgar 5 min < 7", "APGAR5_MENOR7", "PN", "Exploratorio", "Total (2018–2020, 2022–2023)", "OTROS",
  "Ingreso materno a UCI", "UCI_MATERNA", "P1T", "Exploratorio", "Total", "OTROS")
pob_lab <- c(P1T = "Feto único ≥ 37 sem (P1T)", P2 = "P1T sin cesárea previa (P2)",
             PV = "Partos vaginales de P1T (PV)", PN = "RN vivos de P1T (PN)")
den_lab <- c(P1T = "Todas las mujeres de P1T", P2 = "Todas las mujeres de P2",
             PV = "Solo partos vaginales", PN = "Solo RN vivos")
aj_lab <- c(P2 = "Edad (rcs, 3 nodos), instrucción, estado civil, afiliación, grupo cultural, año",
            OTROS = "Igual que P2 + cesárea previa",
            OASIS_R = "Reducido: edad lineal, instrucción, año (3 cat.), cesárea previa (sensibilidad: conjunto completo)")
R$t4 <- est |> rowwise() |> mutate(
  pobl = list(dat[[pob]] & (var != "APGAR5_MENOR7" | !(dat$ANIO %in% 2021))),
  cc = list(complete.cases(dat[, vars_de(AJUSTE[[ajuste]])])),
  Población = pob_lab[pob], Denominador = den_lab[pob], Ajuste = aj_lab[ajuste],
  N_pob = sum(pobl),
  falt = mean(is.na(dat[[var]][pobl])),
  falt_si = mean(is.na(dat[[var]][pobl & dat$PSICO == "SI"])),
  falt_no = mean(is.na(dat[[var]][pobl & dat$PSICO == "NO"])),
  N_analizable = sum(pobl & !is.na(dat[[var]]) & cc),
  Eventos = sum(dat[[var]][pobl & !is.na(dat[[var]]) & cc] == 1),
  Parametros = n_par(AJUSTE[[ajuste]]),
  EPV = Eventos / Parametros,
  EPV_completo = Eventos / n_par(AJUSTE$OTROS),
  Medidas = "RP (Poisson, varianza robusta HC0) y DR por 100 (estandarización)"
) |> ungroup() |> select(-pobl, -cc)
CSV$estimandos <- R$t4 |> rename(Variable = var, Poblacion_codigo = pob, Ajuste_codigo = ajuste)
TX$falt5 <- R$t4 |> filter(falt >= 0.05) |> pull(Desenlace)
TX$faltdif <- R$t4 |> filter(abs(falt_si - falt_no) > 0.05) |> pull(Desenlace)
R$t4_doc <- R$t4 |> transmute(Jerarquía, Desenlace, Población, Denominador, Estimando = Tipo, Ajuste,
                              `N pobl.` = fmtn(N_pob), `Faltante (%)` = pct(falt),
                              `Falt. SI/NO (%)` = paste(pct(falt_si), "/", pct(falt_no)),
                              `N analizable` = fmtn(N_analizable), Eventos = fmtn(Eventos),
                              `Parámetros` = Parametros, EPV = dec(EPV, 1))
TX$oasis <- R$t4 |> filter(var == "OASIS")

# =============================================================================
# 5. DAG por desenlace (dagitty)
# =============================================================================
# Supuestos estructurales (conocimiento sustantivo; referencias por arista: [FALTA],
# salvo EG: Wilcox et al. 2011, doi:10.1093/aje/kwr230):
#  - Edad, instrucción, estado civil, afiliación, grupo cultural y año -> PSICO y Y.
#  - PARIDAD (no medida) -> PSICO, Y, cesárea previa, vía y momento del parto.
#  - MOTIVACIÓN (no medida) -> PSICO, CONTROLES, Y.
#  - COMORBILIDAD (no medida) -> PSICO, Y, CONTROLES, RIESGO al ingreso y momento del parto.
#  - RIESGO/SCORE al ingreso: posterior a la exposición (descendiente de PSICO).
#  - MOMENTO_PARTO (inicio/decisión del parto) -> EG. La EG es una consecuencia del
#    momento del parto. En cesárea, el propio desenlace (cesárea programada) fija el
#    momento. La restricción a EG ≥ 37 equivale a condicionar en EG.
#  - Acompañamiento, anestesia, posición, vía del parto y manejo activo: mediadores.
CONF <- c("EDAD", "INSTRUCCION", "ESTADO_CIVIL", "AFILIACION", "GRUPO_CULTURAL", "ANIO")
LAT  <- c("PARIDAD", "MOTIVACION", "COMORBILIDAD")
dag_edges <- function(Y, tipo, restringe_cprev) {
  e <- c(paste(CONF, "-> PSICO"), paste(CONF, "-> Y"),
         "GRUPO_CULTURAL -> INSTRUCCION", "INSTRUCCION -> AFILIACION", "EDAD -> PARIDAD",
         "PARIDAD -> PSICO", "PARIDAD -> Y",
         "MOTIVACION -> PSICO", "MOTIVACION -> CONTROLES", "MOTIVACION -> Y", "CONTROLES -> PSICO",
         "COMORBILIDAD -> PSICO", "COMORBILIDAD -> Y", "COMORBILIDAD -> CONTROLES",
         "COMORBILIDAD -> RIESGO_INGRESO", "PSICO -> RIESGO_INGRESO",
         "PSICO -> ACOMPANAMIENTO", "ACOMPANAMIENTO -> Y",
         "PSICO -> MOMENTO_PARTO", "PARIDAD -> MOMENTO_PARTO", "COMORBILIDAD -> MOMENTO_PARTO",
         "EDAD -> MOMENTO_PARTO", "MOMENTO_PARTO -> EG")
  if (!restringe_cprev) e <- c(e, "PARIDAD -> CESAREA_PREVIA", "CESAREA_PREVIA -> PSICO", "CESAREA_PREVIA -> Y",
                               "CESAREA_PREVIA -> MOMENTO_PARTO")
  if (tipo == "cesarea") e <- c(e, "PSICO -> ANESTESIA", "ANESTESIA -> Y", "Y -> MOMENTO_PARTO")
  if (tipo != "cesarea") {
    e <- c(e, "PSICO -> ANESTESIA", "ANESTESIA -> VIA_PARTO", "PSICO -> VIA_PARTO", "PARIDAD -> VIA_PARTO",
           "EDAD -> VIA_PARTO", "CESAREA_PREVIA -> VIA_PARTO", "VIA_PARTO -> Y",
           "VIA_PARTO -> MOMENTO_PARTO", "MOMENTO_PARTO -> Y")
  }
  if (tipo == "vaginal") e <- c(e, "PSICO -> POSICION", "POSICION -> Y", "ANESTESIA -> Y")
  if (tipo == "hemorragia") e <- c(e, "VIA_PARTO -> MANEJO_ACTIVO", "MANEJO_ACTIVO -> Y")
  gsub("\\bY\\b", Y, e)
}
build_dag <- function(e, Y, latentes = TRUE) {
  if (!latentes) e <- e[!sapply(e, function(z) any(sapply(LAT, grepl, x = z)))]
  nodes <- unique(trimws(unlist(strsplit(e, "->"))))
  tag <- ifelse(nodes == "PSICO", " [exposure]", ifelse(nodes == Y, " [outcome]",
                ifelse(nodes %in% LAT, " [latent]", "")))
  dagitty(paste0("dag {\n", paste0("  ", nodes, tag, collapse = "\n"), "\n",
                 paste0("  ", e, collapse = "\n"), "\n}"))
}
dag_def <- tribble(
  ~Desenlace, ~Y, ~tipo, ~cprev_restr, ~condiciona_via,
  "Cesárea (P2, primario)", "CESAREA", "cesarea", TRUE, FALSE,
  "Episiotomía (PV, secundario)", "EPISIOTOMIA", "vaginal", FALSE, TRUE,
  "Hemorragia posparto (P1T, secundario)", "HEMORRAGIA", "hemorragia", FALSE, FALSE,
  "Apego precoz (PN, secundario)", "APEGO_PRECOZ", "apego", FALSE, FALSE,
  "Desgarro III–IV (PV, exploratorio)", "OASIS", "vaginal", FALSE, TRUE)
set_txt <- function(s) if (length(s) == 0) "Ninguno: no identificable" else
  paste(sapply(s, function(z) paste0("{", paste(sort(z), collapse = ", "), "}")), collapse = " | ")
PROHIB <- c("EG", "CONTROLES", "RIESGO_INGRESO", "ANESTESIA", "ACOMPANAMIENTO", "POSICION", "VIA_PARTO", "MANEJO_ACTIVO")
open_bias <- function(g, Y, Z) {
  pp <- paths(g, "PSICO", Y, Z = Z, directed = FALSE, limit = 200000)
  pp$paths[pp$open & grepl("<-", pp$paths)]
}
dag_res <- list(); dags <- list(); dag_code <- list(); minsets <- list()
for (i in seq_len(nrow(dag_def))) {
  dd <- dag_def[i, ]
  e <- dag_edges(dd$Y, dd$tipo, dd$cprev_restr)
  g  <- build_dag(e, dd$Y, TRUE); g_op <- build_dag(e, dd$Y, FALSE)
  dags[[dd$Y]] <- g; dag_code[[dd$Y]] <- as.character(g)
  s_lat <- adjustmentSets(g, type = "minimal")
  s_op  <- adjustmentSets(g_op, type = "minimal")
  minset <- if (length(s_op)) sort(s_op[[1]]) else character(0)
  minsets[[dd$Y]] <- minset
  user_set <- if (dd$cprev_restr) CONF else c(CONF, "CESAREA_PREVIA")
  user_ok <- isAdjustmentSet(g_op, user_set)
  pro <- intersect(PROHIB, names(g_op))
  pro_ok <- sapply(pro, function(v) isAdjustmentSet(g_op, union(minset, v)))
  Zsel <- c("EG", if (dd$condiciona_via) "VIA_PARTO")
  ob0_op <- open_bias(g_op, dd$Y, minset)                     # sin selección
  ob_op  <- open_bias(g_op, dd$Y, union(minset, Zsel))        # con restricción
  ob_full <- open_bias(g, dd$Y, union(minset, Zsel))
  nuevo_eg_op <- setdiff(open_bias(g_op, dd$Y, union(minset, "EG")), ob0_op)
  ob_lat <- ob_full[sapply(ob_full, function(z) any(sapply(LAT, grepl, x = z)))]
  ob_via <- if (dd$condiciona_via) ob_full[grepl("VIA_PARTO", ob_full)] else character(0)
  extra_full <- sapply(c("CONTROLES", "RIESGO_INGRESO"), function(v)
    length(setdiff(open_bias(g, dd$Y, union(union(minset, Zsel), v)), ob_full)))
  bloq_full <- sapply(c("CONTROLES", "RIESGO_INGRESO"), function(v)
    length(setdiff(ob_full, open_bias(g, dd$Y, union(union(minset, Zsel), v)))))
  dag_res[[i]] <- tibble(
    Desenlace = dd$Desenlace,
    `Conjunto mínimo con PARIDAD/MOTIVACIÓN/COMORBILIDAD latentes` = set_txt(s_lat),
    `Conjunto mínimo operativo (sin latentes)` = set_txt(s_op),
    `¿El conjunto aprobado es suficiente (DAG operativo)?` = ifelse(user_ok, "Sí", "No"),
    `Añadir variable prohibida invalida el ajuste` = paste(
      ifelse(pro_ok, paste0(pro, ": no"), paste0(pro, ": SÍ")), collapse = "; "),
    `Selección por diseño` = paste(c("EG ≥ 37", if (dd$condiciona_via) "parto vaginal"), collapse = " + "),
    `Caminos sesgados nuevos al restringir EG ≥ 37 (DAG operativo)` = length(nuevo_eg_op),
    `Caminos sesgados abiertos con selección (DAG operativo)` = length(ob_op),
    `Caminos sesgados abiertos por latentes (DAG completo)` = length(ob_lat),
    `Caminos abiertos por condicionar en la vía` = length(ob_via),
    `DAG completo: +CONTROLES abre / bloquea` = sprintf("%d / %d", extra_full[1], bloq_full[1]),
    `DAG completo: +RIESGO abre / bloquea` = sprintf("%d / %d", extra_full[2], bloq_full[2]),
    `Ejemplos (restricción EG)` = paste(head(nuevo_eg_op[order(nchar(nuevo_eg_op))], 2), collapse = " ; "))
}
R$t5 <- bind_rows(dag_res)
CSV$dag_conjuntos <- R$t5
writeLines(unlist(lapply(names(dag_code), function(k) c(paste0("## ", k), dag_code[[k]], ""))),
           file.path(DIR_CSV, "DAG_codigo_dagitty.txt"))
TX$eg_cesarea <- R$t5$`Caminos sesgados nuevos al restringir EG ≥ 37 (DAG operativo)`[1]

# ---- figuras de DAG -----------------------------------------------------------
COORD <- tribble(~name, ~x, ~y,
  "EDAD", -5, 4, "ESTADO_CIVIL", -3, 4, "GRUPO_CULTURAL", -1, 4, "INSTRUCCION", 1, 4,
  "AFILIACION", 3, 4, "ANIO", 5, 4, "CESAREA_PREVIA", -6.6, 2.6,
  "PSICO", -5, 1, "Y", 5, 1,
  "ACOMPANAMIENTO", 0, 2.1, "ANESTESIA", -1.6, 0.25, "POSICION", 1.6, 0.25,
  "VIA_PARTO", 1.6, -1.1, "MANEJO_ACTIVO", 4.0, -0.6,
  "MOMENTO_PARTO", 6.4, -1.0, "EG", 6.6, -2.7,
  "CONTROLES", -6.6, -0.8, "RIESGO_INGRESO", -2.8, -1.6,
  "PARIDAD", -0.6, -2.8, "MOTIVACION", -6.6, -2.6, "COMORBILIDAD", 3.2, -2.8)
lab_es <- c(EDAD = "Edad", INSTRUCCION = "Instrucción", ESTADO_CIVIL = "Estado civil",
            AFILIACION = "Afiliación", GRUPO_CULTURAL = "Grupo cultural", ANIO = "Año",
            EG = "EG al parto\n(restricción ≥ 37)", MOMENTO_PARTO = "Momento\ndel parto",
            CESAREA_PREVIA = "Cesárea previa", PSICO = "Psicoprofilaxis",
            ACOMPANAMIENTO = "Acompañamiento", ANESTESIA = "Anestesia/analgesia", POSICION = "Posición",
            VIA_PARTO = "Vía del parto", MANEJO_ACTIVO = "Manejo activo", CONTROLES = "Controles\nprenatales",
            RIESGO_INGRESO = "Riesgo/score\nal ingreso", PARIDAD = "Paridad\n(no medida)",
            MOTIVACION = "Motivación\n(no medida)", COMORBILIDAD = "Comorbilidad\n(no medida)",
            CESAREA = "Cesárea", OASIS = "Desgarro III–IV", EPISIOTOMIA = "Episiotomía",
            HEMORRAGIA = "Hemorragia", APEGO_PRECOZ = "Apego precoz")
ROLCOL <- c("Exposición" = "#2B6CB0", "Desenlace" = "#C05621", "Ajuste (conjunto mínimo)" = "#2F855A",
            "No medida (latente)" = "#A0AEC0", "Mediador/posexposición: no ajustar" = "#D69E2E",
            "Temporalidad dudosa / solo sensibilidad" = "#9F7AEA", "Selección (restricción por diseño)" = "#E53E3E")
plot_dag <- function(g, Y, minset, titulo, condiciona_via) {
  ed <- as_tibble(dagitty::edges(g)) |> select(v, w)
  nodes <- names(g)
  co <- COORD |> mutate(name = ifelse(name == "Y", Y, name)) |> filter(name %in% nodes)
  rol <- case_when(co$name == "PSICO" ~ "Exposición", co$name == Y ~ "Desenlace",
                   co$name %in% LAT ~ "No medida (latente)",
                   co$name == "EG" | (co$name == "VIA_PARTO" & condiciona_via) ~ "Selección (restricción por diseño)",
                   co$name %in% minset ~ "Ajuste (conjunto mínimo)",
                   co$name %in% c("CONTROLES", "RIESGO_INGRESO") ~ "Temporalidad dudosa / solo sensibilidad",
                   TRUE ~ "Mediador/posexposición: no ajustar")
  co$rol <- factor(rol, levels = names(ROLCOL)); co$lab <- lab_es[co$name]
  ee <- ed |> left_join(co |> select(v = name, x, y), by = "v") |>
    left_join(co |> select(w = name, xend = x, yend = y), by = "w") |>
    mutate(dx = xend - x, dy = yend - y, L = sqrt(dx^2 + dy^2),
           x0 = x + dx / L * 0.55, y0 = y + dy / L * 0.42,
           x1 = xend - dx / L * 0.62, y1 = yend - dy / L * 0.48, lat = v %in% LAT)
  ggplot() +
    geom_segment(data = ee, aes(x0, y0, xend = x1, yend = y1, linetype = lat, colour = lat),
                 arrow = arrow(length = unit(1.5, "mm"), type = "closed"), linewidth = .3, show.legend = FALSE) +
    scale_linetype_manual(values = c(`FALSE` = "solid", `TRUE` = "22")) +
    scale_colour_manual(values = c(`FALSE` = "grey35", `TRUE` = "grey60")) +
    geom_point(data = co, aes(x, y, fill = rol), shape = 22, size = 0, alpha = 0) +
    geom_label(data = co, aes(x, y, label = lab, fill = rol), size = 2.3, lineheight = .9, key_glyph = "point",
               linewidth = 0.15, colour = "white", fontface = "bold", label.padding = unit(0.18, "lines")) +
    scale_fill_manual(values = ROLCOL, drop = TRUE, name = NULL) +
    coord_cartesian(xlim = c(-7.6, 7.6), ylim = c(-3.4, 4.6)) +
    labs(title = titulo,
         subtitle = str_wrap(paste0("Conjunto mínimo operativo: ", paste(lab_es[minset], collapse = ", "),
                   ". La EG es consecuencia del momento del parto; no se ajusta (restricción ≥ 37 sem por diseño). ",
                   "Flechas discontinuas: variables no medidas; con ellas ningún conjunto medido es suficiente."), 140)) +
    theme_void(base_size = 8) +
    theme(legend.position = "bottom", plot.title = element_text(face = "bold", size = 9),
          plot.subtitle = element_text(size = 7), plot.margin = margin(6, 6, 6, 6)) +
    guides(fill = guide_legend(nrow = 2, override.aes = list(shape = 22, size = 4, alpha = 1, colour = "white")))
}
unlink(list.files(DIR_FIG, pattern = "^FigS1_", full.names = TRUE))
fig_dag <- character(0)
for (i in seq_len(nrow(dag_def))) {
  dd <- dag_def[i, ]
  p <- plot_dag(dags[[dd$Y]], dd$Y, minsets[[dd$Y]], sprintf("DAG %d. %s", i, dd$Desenlace), dd$condiciona_via)
  nm <- sprintf("FigS1_%d_DAG_%s", i, dd$Y)
  save_fig(p, nm, 8, 5.6); fig_dag[dd$Y] <- file.path(DIR_FIG, paste0(nm, ".png"))
}

# =============================================================================
# 6. Guardar base de Fase 2
# =============================================================================
f_out <- "bases_derivadas/COHORTE_ANALITICA_FASE2.rds"
attr(dat, "AJUSTE") <- AJUSTE
saveRDS(dat, f_out)
saveRDS(list(est = est, AJUSTE = AJUSTE, dags = dag_code, minsets = minsets),
        "bases_derivadas/FASE2_ESPECIFICACION.rds")
for (k in names(CSV)) write_excel_csv(CSV[[k]], file.path(DIR_CSV, paste0(k, ".csv")))
cat(c(sprintf("## %s — 02_poblaciones.R (v2, decisiones de Fase 2 aprobadas)", format(Sys.time(), "%Y-%m-%d %H:%M")),
      "- EG no se ajusta (Wilcox 2011, doi:10.1093/aje/kwr230). Poblaciones principales restringidas a ≥ 37 sem: P1T, P2, PV, PN.",
      "- Pretérmino (PRET) = sensibilidad descriptiva. 137 con tipo de nacimiento no registrado: incluidos en *_S137 (sensibilidad).",
      "- CESAREA_PREVIA se añade al ajuste fuera de P2. OASIS pasa a exploratorio con ajuste reducido.",
      "- Regla de agrupación: categorías clínicas; fusión si < 5 % de P0 (ver regla_agrupacion.csv); < 10 eventos se verifica en 04_modelos.R.",
      sprintf("- EDAD_FINAL = %s (concordancia %s %% < 95 %%).", EDAD_FUENTE, pct(TX$conc_edad)),
      sprintf("- Base: %s; especificación: bases_derivadas/FASE2_ESPECIFICACION.rds.", f_out), ""),
    file = "bases_derivadas/LOG_CAMBIOS.md", sep = "\n", append = TRUE)

# =============================================================================
# 7. DOCX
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
Bl <- function(...) doc <<- body_add_par(doc, paste0("• ", ...), style = "Normal")
TB <- function(df, cap, size = 8) { doc <<- body_add_flextable(doc, ft(df, cap, size)); P("") }
IMG <- function(f, w = 6.5, h = 5) { doc <<- body_add_img(doc, f, width = w, height = h); P("") }

doc <- body_add_par(doc, "Fase 2 — Poblaciones, estimandos y DAG. Psicoprofilaxis obstétrica, Hospital General Docente de Calderón (HGDC) 2018–2023 (versión 2)", style = "heading 1")
P("Generado por scripts/02_poblaciones.R el ", format(Sys.Date(), "%d/%m/%Y"),
  ". Incorpora las decisiones aprobadas por el investigador tras la versión 1. Las cifras están también en productos/fase2_csv/.")

H1("1. Edad materna al parto")
TB(R$t1a, "Tabla 1a. Verificación del siglo en FECHA NACIMI. MADRE")
P(sprintf("El parseo %%y asigna 00–68 a 20xx. Se corrigió con −100 años cuando la madre habría nacido < 9 años antes del parto. Hay %s madres con año de nacimiento < 1950: en %s casos FECHA NACIMI. MADRE coincide con la fecha del parto (se registró la fecha del parto en el campo materno). Es un error de origen, no del parseo.",
  fmtn(TX$fnm_pre1950), fmtn(TX$fnm_igual_parto)))
TB(R$t1b, "Tabla 1b. Distribución de las tres medidas de edad")
TB(R$t1c, "Tabla 1c. Concordancia ±1 año entre EDAD_AL_PARTO y EDAD_ALT por año")
P(sprintf("Concordancia global ±1 año: %s %% (n = %s) < 95 %% → EDAD_FINAL = %s = EDAD_VALIDADA − (2024 − año del parto). DE: EDAD_AL_PARTO %s frente a EDAD_ALT %s años. EDAD_ALT tiene un error de construcción de ±1 año. Los valores < 10 o > 55 años (n = %d) pasan a NA.",
  pct(TX$conc_edad), fmtn(TX$conc_n), EDAD_FUENTE, R$t1b$DE[2], R$t1b$DE[3], TX$edad_impl))

H1("2. Variables derivadas y regla de agrupación")
TB(R$t2, "Tabla 2a. Definiciones operativas", size = 7)
P("Regla de agrupación (aprobada): las categorías se definen solo por criterio clínico. Toda categoría con < 5 % de P0 se fusiona con su par clínico preespecificado (instrucción: ninguna + primaria/básica; estado civil: divorciada/viuda + soltera = sin pareja; grupo cultural: categorías no mestizas = no mestiza). Si una categoría tiene < 10 eventos en un desenlace, se aplica la siguiente fusión clínica preespecificada (instrucción: secundaria + superior; estado civil: con/sin pareja). Esto se verifica y documenta por desenlace en 04_modelos.R. No se usan p-valores para agrupar.")
TB(R$t2c, "Tabla 2b. Aplicación de la regla < 5 % en P0", size = 7)
TB(R$t2b, "Tabla 2c. Categorías finales de las covariables", size = 7)

H1("3. Poblaciones y diagrama de flujo")
IMG(file.path(DIR_FIG, "Figura1_flujo.png"), 6.5, 5.36)
P("Figura 1. Diagrama de flujo con N y motivo de cada exclusión.")
TB(R$t3, "Tabla 3. Construcción de las poblaciones", size = 7)
P("Notas: (i) las 8 filas de diferencia entre la maestra y la analítica son 6 abortos/legrados y 2 registros con PSICO_VALIDADA = NA. ",
  sprintf("(ii) Los %s registros con tipo de nacimiento no registrado se excluyen del análisis principal y se incluyen en una sensibilidad. ", fmtn(fl$ex_tn)),
  sprintf("(iii) Los %s partos pretérmino de feto único se describen por separado (sensibilidad descriptiva), sin modelos.", fmtn(fl$ex_pret)))

H1("4. Estimandos")
TB(R$t4_doc, "Tabla 4. Desenlace, población, denominador, tipo de estimando, conjunto de ajuste y factibilidad", size = 6.5)
P("Medidas: RP (Poisson log con varianza robusta HC0), cruda y ajustada, y diferencia de riesgos ajustada por estandarización (por 100 partos), con IC 95 %. Los p-valores no sustituyen a los IC. Exposición: PSICO (≥ 1 sesión frente a 0). Secundaria: SESIONES_CAT (0–6+) con spline rcs de 3 nodos; exploratoria.")
P("Estimandos condicionales: episiotomía, OASIS, desgarro de cualquier grado y posición se estiman solo entre partos vaginales. La vía del parto es posterior a la exposición, de modo que no son efectos totales. Todas las poblaciones principales se restringen a ≥ 37 semanas: los estimandos son de mujeres que llegan a término.")
P(sprintf("OASIS (exploratorio): %s eventos; %d parámetros con el ajuste reducido (EPV %s); con el conjunto completo, EPV %s, que se reporta como sensibilidad.",
  fmtn(TX$oasis$Eventos), TX$oasis$Parametros, dec(TX$oasis$EPV, 1), dec(TX$oasis$EPV_completo, 1)))
P(sprintf("Faltante del desenlace ≥ 5 %%: %s. Faltante diferencial (> 5 puntos entre grupos): %s. El análisis principal es de caso completo.",
  ifelse(length(TX$falt5), paste(TX$falt5, collapse = ", "), "ninguno"),
  ifelse(length(TX$faltdif), paste(TX$faltdif, collapse = ", "), "ninguno")))

H1("5. DAG por desenlace y conjunto mínimo de ajuste")
P("Los DAG codifican supuestos sustantivos [FALTA: referencias por arista, salvo la EG]. La EG al parto se modela como consecuencia del momento del parto (MOMENTO_PARTO → EG). En la cesárea, el propio desenlace fija el momento (cesárea programada). La EG no se ajusta: es un mediador/colisionador cuyo ajuste puede sesgar e incluso invertir asociaciones (Wilcox AJ, Weinberg CR, Basso O. Am J Epidemiol 2011;174:1062–8. doi:10.1093/aje/kwr230). El código dagitty está en productos/fase2_csv/DAG_codigo_dagitty.txt.")
TB(R$t5 |> select(1:6), "Tabla 5a. Conjuntos de ajuste derivados de los DAG", size = 6.5)
TB(R$t5 |> select(1, 7:10, 13), "Tabla 5b. Caminos no causales abiertos por la selección del diseño y por las variables no medidas", size = 6.5)
TB(R$t5 |> select(1, 11, 12), "Tabla 5c. Efecto de añadir controles o riesgo al ingreso en el DAG completo (caminos sesgados que abre / bloquea)", size = 7)
P("Lectura:")
Bl("Con la paridad, la motivación y la comorbilidad no medidas, ningún desenlace es identificable. Las RP ajustadas conservan confusión residual. De ahí el valor E, el tipping-point de nuliparidad (sensibilidad principal) y la sensibilidad por controles.")
Bl("En el DAG operativo, el conjunto aprobado es suficiente para todos los desenlaces: los cinco factores sociodemográficos + año, y + cesárea previa fuera de P2.")
Bl(sprintf("Restringir a EG ≥ 37 equivale a condicionar en un descendiente de MOMENTO_PARTO, que es un colisionador entre PSICO y el desenlace (y la paridad). En el DAG operativo, esa restricción abre %d camino(s) sesgado(s) nuevo(s) para la cesárea, p. ej., PSICO → MOMENTO_PARTO ← CESAREA. Es el sesgo de selección descrito por Wilcox et al. y no se puede eliminar con estos datos. Su magnitud depende de cuántos partos cruzan el umbral de 37 semanas por efecto de la exposición o de la vía; se declara como limitación. La restricción se mantiene porque reduce el sesgo de tiempo inmortal (decisión aprobada).", TX$eg_cesarea))
Bl("Para episiotomía y OASIS, condicionar en el parto vaginal abre además caminos PSICO → VÍA ← PARIDAD → Y que no pueden bloquearse.")
Bl("Ajustar por mediadores, por la EG o por RIESGO/SCORE al ingreso invalida el estimando del efecto total (Tablas 5a y 5c). Los controles prenatales abren y bloquean caminos en el DAG completo (efecto neto incierto): solo en la sensibilidad S3.")
for (i in seq_len(nrow(dag_def))) {
  IMG(fig_dag[dag_def$Y[i]], 6.5, 4.55)
  P(sprintf("Figura S1.%d. DAG para %s.", i, dag_def$Desenlace[i]))
}
H1("6. Limitación estructural por paridad")
P("Sin acceso a la paridad. En P2 (sin cesárea previa), la variación de paridad se limita a nulíparas frente a multíparas sin cesárea previa (equivalente a los grupos de Robson 1–2 frente a 3–4 entre los partos únicos a término). Los grupos con cesárea previa (Robson 5) quedan excluidos por diseño.")

md5_fin <- tools::md5sum(c(F_ANA, F_MAE))
stopifnot(identical(unname(md5_ini), unname(md5_fin)))
P("Integridad: MD5 de las fuentes idéntico antes y después.")
print(doc, target = "productos/FASE2_ESTIMANDOS.docx")
writeLines(capture.output(sessionInfo()), "productos/sessionInfo_02_poblaciones.txt")
cat("OK: productos/FASE2_ESTIMANDOS.docx\n")
