# Ejecutar desde la raíz del proyecto. Solo lee las bases y genera la Figura 1.
library(grid)
Sys.setenv(TZ = "America/Guayaquil")

cohorte <- readRDS("bases_derivadas/COHORTE_ANALITICA_FASE2.rds")
maestra <- readRDS("bases_limpias/BASE_OBSTETRICA_LIMPIA_2018_2023.rds")
poblaciones <- c("P0", "P1", "P1T", "P2", "PV", "PN")

# La base maestra conserva los registros excluidos antes de construir P0.
exclusiones <- c(
  aborto = sum(maestra$EXCLUIR_ABORTO),
  sin_exposicion = sum(!maestra$EXCLUIR_ABORTO & is.na(maestra$PSICO_VALIDADA)),
  multiple = sum(cohorte$P0 & cohorte$TIPO_NAC %in% c("GEMELAR", "MULTIPLE")),
  nacimiento = sum(cohorte$P0 & !cohorte$TIPO_NAC %in% c("UNICO", "GEMELAR", "MULTIPLE")),
  edad_gestacional = sum(cohorte$P1 & is.na(cohorte$EG)),
  pretermino = sum(cohorte$P1 & cohorte$EG < 37, na.rm = TRUE),
  cesarea_previa = sum(cohorte$P1T & cohorte$CESAREA_PREVIA),
  cesarea_actual = sum(cohorte$P1T & cohorte$TIPO_PARTO %in% "CESAREA"),
  parto = sum(cohorte$P1T & is.na(cohorte$TIPO_PARTO)),
  nacido_muerto = sum(cohorte$P1T & cohorte$NACIDO_VIVO %in% "NO"),
  dato_neonatal = sum(cohorte$P1T & is.na(cohorte$NACIDO_VIVO))
)
ex <- as.list(exclusiones)

# Replica el criterio de casos completos de ajustar_rp() sin ajustar el modelo.
ajuste <- attr(cohorte, "AJUSTE")$P2
stopifnot("Conjunto de ajuste de P2 disponible" = length(ajuste) > 0)
covariables <- unique(sub("^rcs\\((\\w+),.*$", "\\1", ajuste))
variables_modelo <- c("CESAREA", "PSICO", covariables)
stopifnot("Variables del modelo disponibles" = all(variables_modelo %in% names(cohorte)))
p2 <- cohorte[cohorte$P2, ]
n_completos <- sum(complete.cases(p2[, variables_modelo]))
n_incompletos <- nrow(p2) - n_completos

resumir <- function(sin_psico, con_psico) {
  c(N = length(sin_psico), sin = sum(sin_psico, na.rm = TRUE),
    con = sum(con_psico, na.rm = TRUE), faltante = sum(is.na(sin_psico)))
}
conteos <- rbind(
  Maestra = resumir(maestra$PSICO_VALIDADA == "NO", maestra$PSICO_VALIDADA == "SI"),
  t(vapply(poblaciones, function(p) {
    sesiones <- cohorte$SESIONES[cohorte[[p]]]
    resumir(sesiones == 0, sesiones >= 1)
  }, numeric(4)))
)
n <- as.list(setNames(conteos[, "N"], rownames(conteos)))

# Las cifras históricas se usan exclusivamente como referencias de control.
stopifnot(
  "Master obstetric dataset y exclusiones iniciales (23.621, 6 y 2)" =
    n$Maestra == 23621 && ex$aborto == 6 && ex$sin_exposicion == 2,
  "23.621 − 8 = 23.613 (P0)" =
    n$Maestra - ex$aborto - ex$sin_exposicion == n$P0 && n$P0 == 23613,
  "Exclusiones de P0 (123 y 137)" = ex$multiple == 123 && ex$nacimiento == 137,
  "23.613 − 260 = 23.353 (P1)" =
    n$P0 - ex$multiple - ex$nacimiento == n$P1 && n$P1 == 23353,
  "23.353 − 3 − 2.261 = 21.089 (P1T)" =
    ex$edad_gestacional == 3 && ex$pretermino == 2261 &&
    n$P1 - ex$edad_gestacional - ex$pretermino == n$P1T && n$P1T == 21089,
  "P2 + antecedente registrado de cesárea = P1T" = n$P2 + ex$cesarea_previa == n$P1T,
  "PV + exclusiones de PV = P1T" = n$PV + ex$cesarea_actual + ex$parto == n$P1T,
  "PN + exclusiones de PN = P1T" = n$PN + ex$nacido_muerto + ex$dato_neonatal == n$P1T,
  "Con + sin psicoprofilaxis = N en cada población analítica" =
    all(rowSums(conteos[poblaciones, c("sin", "con")]) == conteos[poblaciones, "N"]),
  "Exposición por sesiones coincide con la del modelo" =
    all((cohorte$SESIONES == 0 & cohorte$PSICO %in% "NO") |
        (cohorte$SESIONES >= 1 & cohorte$PSICO %in% "SI")),
  "Exposición de la base maestra, incluidos registros sin información" =
    sum(conteos["Maestra", c("sin", "con", "faltante")]) == n$Maestra,
  "Main model for cesarean delivery (17.612 completos, 164 incompletos)" =
    n_completos == 17612 && n_incompletos == 164
)

formato_n <- function(x) formatC(x, format = "d", big.mark = ".", decimal.mark = ",")
formato_pct <- function(x) paste0(formatC(100 * x, format = "f", digits = 1, decimal.mark = ","), " %")
sin_psico <- "No documented childbirth preparation (0 sessions)"
con_psico <- "Documented childbirth preparation (≥ 1 session)"
sin_dato <- "Missing exposure data"
titulos <- c(
  Maestra = "Master obstetric dataset",
  P0 = "P0 · Initial cohort of obstetric events",
  P1 = "P1 · Singleton pregnancies",
  P1T = "P1T · Term singleton pregnancies (≥ 37 weeks)",
  P2 = "P2 · Term singleton pregnancies with no documented prior cesarean delivery",
  PV = "PV · Vaginal deliveries in P1T",
  PN = "PN · Liveborn infants in P1T"
)
motivos <- c("Abortion or uterine curettage", sin_dato, "Multifetal gestation",
             "Missing plurality data*", "Missing gestational age",
             "Preterm delivery**", "Documented prior cesarean delivery",
             "Cesarean delivery", "Missing delivery mode", "Stillbirth", "Missing vital status at birth")
names(motivos) <- names(exclusiones)

fila <- function(tipo, poblacion, concepto, cantidad, denominador = NA_integer_) {
  data.frame(tipo, poblacion, concepto, n = cantidad, N_denominador = denominador,
             porcentaje = 100 * cantidad / denominador)
}
tabla <- do.call(rbind, lapply(names(titulos), function(p) {
  x <- conteos[p, ]
  filas <- fila("Population", p, titulos[[p]], x[["N"]])
  exposicion <- fila("Exposure", p, c(sin_psico, con_psico), x[c("sin", "con")], x[["N"]])
  if (p == "Maestra") {
    exposicion <- rbind(exposicion, fila("Exposure", p, sin_dato, x[["faltante"]], x[["N"]]))
  }
  rbind(filas, exposicion)
}))
tabla <- rbind(tabla, fila("Exclusion", rep(c("Maestra", "P0", "P1", "P1T → P2",
                                             "P1T → PV", "P1T → PN"), c(2, 2, 2, 1, 2, 2)),
                          unname(motivos), unname(exclusiones)),
               fila("Model", "P2", c("Complete cases", "Excluded for incomplete data"),
                    c(n_completos, n_incompletos)))

# Coordenadas en centímetros desde el borde superior. Todos los recuadros
# tienen el mismo ancho. El ajuste de línea se mide en cada dispositivo.
ancho <- 17
alto <- 25.77
ancho_caja <- 5.4
centro <- ancho / 2
izquierda <- 2.95
derecha <- ancho - izquierda
fuente <- "Arial"
letra <- 8.25

envolver <- function(linea, estilo) {
  linea <- sub("≥ ([0-9]+) ", "≥\u00a0\\1\u00a0", linea)
  palabras <- strsplit(linea, " ", fixed = TRUE)[[1]]
  lineas <- character()
  actual <- palabras[1]
  for (palabra in palabras[-1]) {
    propuesta <- paste(actual, palabra)
    medida <- convertWidth(grobWidth(textGrob(propuesta, gp = estilo)), "cm", valueOnly = TRUE)
    if (medida > ancho_caja - 0.38) {
      lineas <- c(lineas, actual)
      actual <- palabra
    } else {
      actual <- propuesta
    }
  }
  c(lineas, actual)
}

caja <- function(x, y, altura, titulo, cuerpo, relleno = "#F3F3F3") {
  normal <- gpar(fontfamily = fuente, fontsize = letra)
  negrita <- gpar(fontfamily = fuente, fontsize = letra, fontface = "bold")
  cabecera <- envolver(titulo, negrita)
  detalle <- unlist(lapply(cuerpo, envolver, estilo = normal), use.names = FALSE)
  paso <- 0.318
  margen <- if (length(detalle)) 0.09 else 0
  altura_texto <- paso * (length(cabecera) + length(detalle)) + margen
  if (altura_texto > altura - 0.19) stop("El texto no cabe en el recuadro: ", titulo, " — ", paste(detalle, collapse = " | "))
  grid.rect(unit(x, "cm"), unit(alto - y, "cm"), width = unit(ancho_caja, "cm"),
            height = unit(altura, "cm"), gp = gpar(fill = relleno, col = "#4C4C4C", lwd = 0.8))
  inicio <- y - altura_texto / 2 + paso / 2
  grid.text(c(cabecera, detalle), x = unit(x, "cm"),
            y = unit(alto - inicio - paso * (seq_len(length(cabecera) + length(detalle)) - 1) -
                       c(rep(0, length(cabecera)), rep(margen, length(detalle))), "cm"),
            gp = gpar(fontfamily = fuente, fontsize = letra,
                      fontface = c(rep("bold", length(cabecera)), rep("plain", length(detalle)))))
}

flecha <- function(x, y, punta = TRUE) {
  grid.lines(unit(x, "cm"), unit(alto - y, "cm"), gp = gpar(col = "#383838", fill = "#383838"),
             arrow = if (punta) arrow(length = unit(0.13, "cm"), type = "closed"))
}

poblacion <- function(p, x, y, altura, adicional = character()) {
  valores <- conteos[p, ]
  proporciones <- function(etiqueta, cantidad) {
    pct <- if (cantidad > 0 && cantidad / valores[["N"]] < 0.0005) "< 0,1 %" else
      formato_pct(cantidad / valores[["N"]])
    paste0(etiqueta, ": ", formato_n(cantidad), " ", gsub(" ", "\u00a0", paste0("(", pct, ")")))
  }
  cuerpo <- c(paste("N =", formato_n(valores[["N"]])),
              proporciones(sin_psico, valores[["sin"]]), proporciones(con_psico, valores[["con"]]))
  if (p == "Maestra") cuerpo <- c(cuerpo, proporciones(sin_dato, valores[["faltante"]]))
  caja(x, y, altura, titulos[[p]], c(cuerpo, adicional),
       relleno = if (p == "P2") "#D9D9D9" else "#F3F3F3")
}

excluir <- function(x, y, altura, claves) {
  caja(x, y, altura, "Excluded",
       paste0(motivos[claves], ": ", formato_n(exclusiones[claves])), relleno = "white")
}

dibujar <- function() {
  grid.newpage()
  grid.rect(gp = gpar(fill = "white", col = NA))
  for (tramo in list(c(3.32, 4.10), c(7.02, 7.63), c(10.25, 11.00))) {
    flecha(rep(centro, 2), tramo)
    flecha(c(centro, derecha - ancho_caja / 2), rep(mean(tramo), 2))
  }
  flecha(rep(centro, 2), c(15.07, 15.30), punta = FALSE)
  flecha(c(izquierda, derecha), rep(15.30, 2), punta = FALSE)
  for (x in c(izquierda, centro, derecha)) {
    flecha(rep(x, 2), c(15.30, 15.55))
    flecha(rep(x, 2), c(17.45, 17.80))
    flecha(rep(x, 2), c(21.15, 21.50))
  }

  poblacion("Maestra", centro, 1.77, 3.10)
  excluir(derecha, 3.71, 1.85, c("aborto", "sin_exposicion"))
  poblacion("P0", centro, 5.55, 2.94)
  excluir(derecha, 7.35, 1.92, c("multiple", "nacimiento"))
  poblacion("P1", centro, 8.94, 2.62)
  excluir(derecha, 10.625, 1.85, c("edad_gestacional", "pretermino"))
  poblacion("P1T", centro, 13.035, 4.07, "Postpartum hemorrhage, presence of a labor companion, and maternal ICU admission")
  excluir(izquierda, 16.50, 1.90, "cesarea_previa")
  excluir(centro, 16.50, 1.90, c("cesarea_actual", "parto"))
  excluir(derecha, 16.50, 1.90, c("nacido_muerto", "dato_neonatal"))
  poblacion("P2", izquierda, 19.475, 3.35)
  poblacion("PV", centro, 19.475, 3.35)
  poblacion("PN", derecha, 19.475, 3.35)
  caja(izquierda, 22.50, 2.00, "Main model for cesarean delivery",
       c(paste(formato_n(n_completos), "complete cases"),
         paste0("(", formato_n(n_incompletos), " excluded for incomplete data)")))
  flecha(rep(izquierda, 2), c(23.50, 23.83))
  caja(izquierda, 24.28, 0.90, "Primary outcome: cesarean delivery", character())
  caja(centro, 22.50, 2.00, "Vaginal delivery outcomes",
       "Episiotomy and third- or fourth-degree perineal laceration (exploratory)")
  caja(derecha, 22.50, 2.00, "Neonatal outcomes", "Early mother–infant bonding and neonatal outcomes")

  grid.text(c("* Included in a sensitivity analysis.",
              "** Included only in the supplemental descriptive analysis."),
            x = unit(0.30, "cm"), y = unit(alto - c(25.18, 25.51), "cm"), just = "left",
            gp = gpar(fontfamily = fuente, fontsize = letra))
}

# Preparar los tres formatos antes de sustituir los archivos publicados.
temporal <- tempfile("figura1-")
dir.create(temporal)
renderizar <- function(dispositivo, extension, ...) {
  dispositivo(file.path(temporal, paste0("Figura1_flujo.", extension)), ...)
  on.exit(dev.off())
  dibujar()
}
renderizar(svg, "svg", width = ancho / 2.54, height = alto / 2.54, bg = "white")
# Cairo emite dimensiones sin unidad. Declarar el tamaño físico de impresión.
archivo_svg <- file.path(temporal, "Figura1_flujo.svg")
lineas_svg <- readLines(archivo_svg)
raiz_svg <- which(startsWith(lineas_svg, "<svg "))
stopifnot(length(raiz_svg) == 1L)
lineas_svg[raiz_svg] <- sub('width="[0-9.]+" height="[0-9.]+"',
                           sprintf('width="%gcm" height="%gcm"', ancho, alto),
                           lineas_svg[raiz_svg])
writeLines(lineas_svg, archivo_svg)
renderizar(tiff, "tiff", width = ancho, height = alto, units = "cm", res = 600,
           compression = "lzw", type = "cairo", bg = "white")
renderizar(png, "png", width = ancho, height = alto, units = "cm", res = 600,
           type = "cairo", bg = "white")
dir.create("productos/figuras", recursive = TRUE, showWarnings = FALSE)
dir.create("productos/csv", recursive = TRUE, showWarnings = FALSE)
stopifnot(all(file.copy(list.files(temporal, full.names = TRUE), "productos/figuras", overwrite = TRUE)))
names(tabla) <- c("type", "population", "item", "n", "denominator", "percentage")
tabla$population[tabla$population == "Maestra"] <- "Master dataset"
write.csv2(tabla, "productos/csv/07_figura1_conteos.csv", row.names = FALSE, na = "", fileEncoding = "UTF-8")
writeLines(capture.output(sessionInfo()), "productos/sessionInfo_07_figura1_flujo.txt")
