# Tabla S6. Se carga desde 06_tablas_figuras.R después de definir P2 y sus casos completos.
resumen_anual <- p2 |>
  mutate(Periodo = coalesce(as.character(ANIO_F), "Año no registrado")) |>
  group_by(Periodo) |>
  summarise(
    N = n(), sesiones_n = sum(PSICO == "SI"),
    ces_global_n = sum(CESAREA == 1, na.rm = TRUE), ces_global_N = sum(!is.na(CESAREA)),
    ces_sin_n = sum(PSICO == "NO" & CESAREA == 1, na.rm = TRUE),
    ces_sin_N = sum(PSICO == "NO" & !is.na(CESAREA)),
    ces_con_n = sum(PSICO == "SI" & CESAREA == 1, na.rm = TRUE),
    ces_con_N = sum(PSICO == "SI" & !is.na(CESAREA)), .groups = "drop"
  )
sin_anio <- sum(is.na(p2$ANIO_F))
n_por_anio <- sum(resumen_anual$N[resumen_anual$Periodo %in% as.character(2018:2023)])
stopifnot("La suma de N por año y del N sin año es 17.776" =
            sum(resumen_anual$N) == 17776 && n_por_anio + sin_anio == 17776)
if (sin_anio > 0L) {
  warning(sprintf("Los seis años suman %s registros. %s registros carecen de año.",
                  fmtn(n_por_anio), fmtn(sin_anio)), call. = FALSE)
}

set_p2 <- spec$AJUSTE[[primario$ajuste]]
datos_s6 <- aplicar_regla10(p2[completo, ], primario$var, set_p2)$df
stopifnot("Año calendario como factor y período completo" =
            is.factor(datos_s6$ANIO_F) && "ANIO_F" %in% vars_de(set_p2) &&
            !anyNA(datos_s6$ANIO_3))
periodos <- levels(datos_s6$ANIO_3)
stopifnot(length(periodos) == 3L)
# Los efectos principales de período están contenidos en el factor de año.
# Se añaden dos indicadores de exposición por período, con 2018–2019 de referencia.
terminos <- paste0("PSICO_periodo", 2:3)
for (i in seq_along(terminos)) {
  datos_s6[[terminos[i]]] <- as.integer(datos_s6$PSICO == "SI" &
                                         datos_s6$ANIO_3 == periodos[i + 1L])
}
formula_s6 <- as.formula(paste("CESAREA ~ PSICO +", rhs_set(datos_s6, set_p2),
                               "+", paste(terminos, collapse = " + ")))
modelo_s6 <- glm(formula_s6, data = datos_s6, family = poisson(link = "log"), na.action = na.fail)
stopifnot("El modelo usa 17.612 casos completos" = nobs(modelo_s6) == 17612L,
          "Modelo convergente y de rango completo" = modelo_s6$converged && !anyNA(coef(modelo_s6)))

beta <- coef(modelo_s6)[c("PSICOSI", terminos)]
v_hc0 <- sandwich::vcovHC(modelo_s6, type = "HC0")[names(beta), names(beta)]
contrastes <- cbind(1, rbind(c(0, 0), diag(2)))
log_rp <- drop(contrastes %*% beta)
ee <- sqrt(diag(contrastes %*% v_hc0 %*% t(contrastes)))
z <- qnorm(0.975)
estimaciones_s6 <- tibble(Periodo = periodos, N = as.integer(table(datos_s6$ANIO_3)),
                           RP = exp(log_rp), LI95 = exp(log_rp - z * ee), LS95 = exp(log_rp + z * ee))
b_interaccion <- beta[terminos]
wald_s6 <- drop(crossprod(b_interaccion, solve(v_hc0[terminos, terminos], b_interaccion)))
gl_s6 <- length(terminos)
p_wald_s6 <- pchisq(wald_s6, df = gl_s6, lower.tail = FALSE)

fmt_anual <- function(n, N) ifelse(N == 0, "—", sprintf("%s/%s (%s %%)", fmtn(n), fmtn(N), pct(n / N)))
S6_anual <- resumen_anual |>
  transmute(`Año del parto` = Periodo, `P2, N` = fmtn(N),
            `Psicoprofilaxis` = fmt_anual(sesiones_n, N),
            `Cesárea global` = fmt_anual(ces_global_n, ces_global_N),
            `Cesárea sin sesiones` = fmt_anual(ces_sin_n, ces_sin_N),
            `Cesárea con ≥ 1 sesión` = fmt_anual(ces_con_n, ces_con_N))
S6_rp <- estimaciones_s6 |>
  transmute(Período = Periodo, `Casos completos, N` = fmtn(N), `RP ajustada (IC 95 %)` = ic(RP, LI95, LS95))
S6_wald <- tibble(Prueba = "Wald global de la interacción", `Chi cuadrado` = dec(wald_s6, 3),
                  gl = gl_s6, `Valor p` = dec(p_wald_s6, 4))
CSVF$S6_variacion_temporal <- bind_rows(
  resumen_anual |> mutate(Seccion = "Descriptivo anual", .before = 1),
  estimaciones_s6 |> mutate(Seccion = "RP ajustada por período", .before = 1),
  tibble(Seccion = "Wald global de la interacción", N = nobs(modelo_s6),
         Chi_cuadrado = wald_s6, gl = gl_s6, valor_p = p_wald_s6)
) |> mutate(Analisis = "Exploratorio, no preespecificado", .before = 1)
nota_s6 <- paste(
  "Participación calculada sobre todos los registros de P2 de cada fila.",
  "Porcentajes de cesárea calculados sobre registros con vía del parto conocida dentro del grupo.",
  sprintf("Los años 2018–2023 suman %s registros. La fila de año no registrado concilia el total de %s.",
          fmtn(n_por_anio), fmtn(nrow(p2))),
  sprintf("Poisson con varianza robusta HC0 en %s casos completos. Ajuste idéntico al modelo principal, con año calendario como factor e interacción de exposición por período.",
          fmtn(nobs(modelo_s6)))
)
