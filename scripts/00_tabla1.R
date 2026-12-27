# Definiciones compartidas de la Tabla 1 y la Tabla S4.
variables_tabla1 <- function(dat) dat |> mutate(
  `Edad al parto (años)` = EDAD_FINAL,
  `Edad < 20 años` = factor(ifelse(is.na(EDAD_FINAL), NA, ifelse(EDAD_FINAL < 20, "Sí", "No")), c("No", "Sí")),
  `Instrucción` = INSTRUCCION, `Estado civil` = ESTADO_CIVIL, `Afiliación` = AFILIACION,
  `Grupo cultural` = GRUPO_CULTURAL, `Año del parto` = ANIO_F,
  `Cesárea previa (O34.2/O75.7)` = factor(ifelse(CESAREA_PREVIA, "Sí", "No"), c("No", "Sí")),
  `Z35.6 primigesta muy joven` = factor(ifelse(Z356, "Sí", "No"), c("No", "Sí")),
  `Controles prenatales (n)` = CONTROLES,
  `Controles prenatales` = factor(cut(CONTROLES, c(-Inf, 0, 4, 7, Inf), labels = c("0", "1–4", "5–7", "≥ 8"))),
  `EG al parto (semanas)` = EG,
  `EG < 37 semanas` = factor(ifelse(is.na(EG), NA, ifelse(EG < 37, "Sí", "No")), c("No", "Sí")),
  `Tipo de nacimiento` = factor(case_when(TIPO_NAC %in% "UNICO" ~ "Único",
                                          TIPO_NAC %in% c("GEMELAR", "MULTIPLE") ~ "Gemelar/múltiple",
                                          TRUE ~ "No registrado")),
  `Sesiones (0–6+)` = SESIONES_CAT)
VARS_TABLA1 <- c("Edad al parto (años)", "Edad < 20 años", "Instrucción", "Estado civil", "Afiliación", "Grupo cultural",
          "Año del parto", "Cesárea previa (O34.2/O75.7)", "Z35.6 primigesta muy joven",
          "Controles prenatales (n)", "Controles prenatales", "EG al parto (semanas)", "EG < 37 semanas",
          "Tipo de nacimiento")
tabla1 <- function(d, vars) {
  t1 <- tableone::CreateTableOne(vars = vars, strata = "PSICO", data = d, test = FALSE, addOverall = TRUE)
  pr_t1 <- function(cd) print(t1, smd = TRUE, showAllLevels = TRUE, printToggle = FALSE, noSpaces = TRUE,
                              nonnormal = c("Controles prenatales (n)"), missing = TRUE, explain = TRUE,
                              catDigits = 1, contDigits = cd, missDigits = 1)
  m <- pr_t1(1)                     # media (DE): 1 decimal; %: 1 decimal
  # mediana [RIC]: 0 decimales, calculada desde valores sin redondear (cuantil tipo 7, como tableone)
  mq <- function(x) { q <- quantile(x, c(.5, .25, .75), na.rm = TRUE, type = 7)
    sprintf("%s [%s, %s]", round(q[1]), round(q[2]), round(q[3])) }
  for (v in intersect("Controles prenatales (n)", vars)) {
    r <- startsWith(rownames(m), v) & grepl("median", rownames(m))
    m[r, "Overall"] <- mq(d[[v]]); m[r, "NO"] <- mq(d[[v]][d$PSICO == "NO"]); m[r, "SI"] <- mq(d[[v]][d$PSICO == "SI"])
  }
  smd_num <- tableone::ExtractSmd(t1)[, 1]    # SMD sin redondear
  rn <- rownames(m)                                   # rótulos originales (sin make.names)
  lab <- sapply(rn, function(r) { h <- vars[startsWith(r, vars)]; if (length(h)) h[which.max(nchar(h))] else NA })
  lab[rn == "n"] <- "n"
  est <- trimws(mapply(function(r, l) if (is.na(l)) "" else substring(r, nchar(l) + 1), rn, lab))
  as_tibble(as.data.frame(m, row.names = NULL)) |>
    mutate(Variable = unname(lab), Estadistico = unname(est), .before = 1) |>
    fill(Variable) |> group_by(Variable) |> mutate(Estadistico = first(Estadistico)) |> ungroup() |>
    rename(Nivel = level) |>
    mutate(SMD_num = ifelse(SMD != "" & !is.na(SMD), unname(smd_num[Variable]), NA_real_))
}
VARS_TABLA1_P2 <- setdiff(VARS_TABLA1,
                          c("Cesárea previa (O34.2/O75.7)", "EG < 37 semanas", "Tipo de nacimiento"))
