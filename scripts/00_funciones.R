# =============================================================================
# 00_funciones.R — utilidades comunes (formato, modelos de RP/DR, dosis, DOCX)
# Se carga con source() desde 03–06. No lee ni escribe datos.
# =============================================================================
suppressPackageStartupMessages({
  library(dplyr); library(tidyr); library(stringr); library(tibble); library(readr)
  library(ggplot2); library(officer); library(flextable)
  library(sandwich); library(rms); library(marginaleffects)
})

pct  <- function(x, d = 1) formatC(100 * x, format = "f", digits = d, decimal.mark = ",")
fmtn <- function(x) formatC(round(x), format = "d", big.mark = ".", decimal.mark = ",")
dec  <- function(x, d = 2) ifelse(is.na(x), "", formatC(x, format = "f", digits = d, decimal.mark = ","))
ic   <- function(e, l, u, d = 2) ifelse(is.na(e), "—", sprintf("%s (%s–%s)", dec(e, d), dec(l, d), dec(u, d)))
npct <- function(n, N) sprintf("%s/%s (%s)", fmtn(n), fmtn(N), pct(n / N))

F_DAT  <- "bases_derivadas/COHORTE_ANALITICA_FASE2.rds"
F_SPEC <- "bases_derivadas/FASE2_ESPECIFICACION.rds"
DIR_FIG <- "productos/figuras"
DIR_CSV <- "productos/csv"
dir.create(DIR_CSV, recursive = TRUE, showWarnings = FALSE)
dir.create(DIR_FIG, recursive = TRUE, showWarnings = FALSE)

save_fig <- function(p, nombre, w, h) {
  ggsave(file.path(DIR_FIG, paste0(nombre, ".png")), p, width = w, height = h, dpi = 600, bg = "white")
  ggsave(file.path(DIR_FIG, paste0(nombre, ".tiff")), p, width = w, height = h, dpi = 600,
         bg = "white", device = "tiff", compression = "lzw")
}

# ---- Regla de < 10 eventos por categoría (fusiones clínicas preespecificadas) ----
FUSION2 <- list(
  INSTRUCCION = c("Secundaria" = "Secundaria o más", "Superior" = "Secundaria o más"),
  ESTADO_CIVIL = c("Casada" = "Con pareja (casada/unión libre)", "Unión libre" = "Con pareja (casada/unión libre)"))
vars_de <- function(set) unique(sub("^rcs\\((\\w+),.*$", "\\1", set))

aplicar_regla10 <- function(df, y, set) {
  log <- list()
  for (v in vars_de(set)) {
    x <- df[[v]]
    if (!is.factor(x) && !is.logical(x)) next
    ev <- tapply(df[[y]] == 1, as.character(x), sum)
    if (all(ev >= 10)) next
    if (v %in% names(FUSION2)) {
      xx <- as.character(x); m <- FUSION2[[v]]
      xx[xx %in% names(m)] <- m[xx[xx %in% names(m)]]
      ref0 <- levels(x)[1]; ref <- if (ref0 %in% names(m)) m[[ref0]] else ref0
      df[[v]] <- factor(xx, levels = c(ref, setdiff(sort(unique(xx)), ref)))
      log[[length(log) + 1]] <- sprintf("%s: categoría con < 10 eventos -> %s", v, paste(unique(m), collapse = ", "))
    } else if (v == "ANIO_F") {
      df$ANIO_F <- df$ANIO_3
      log[[length(log) + 1]] <- "ANIO_F: año con < 10 eventos -> 3 categorías (2018–19, 2020–21, 2022–23)"
    } else {
      log[[length(log) + 1]] <- sprintf("%s: < 10 eventos en una categoría (binaria, no fusionable; se mantiene)", v)
    }
  }
  list(df = df, log = if (length(log)) paste(log, collapse = "; ") else "Sin fusiones adicionales")
}

# ---- fórmula con nodos fijos (calculados en la muestra analítica) ------------
rhs_set <- function(df, set) {
  sapply(set, function(v) {
    if (grepl("^rcs\\(", v)) {
      var <- vars_de(v); k <- Hmisc::rcspline.eval(df[[var]], nk = 3, knots.only = TRUE)
      sprintf("rcs(%s, c(%s))", var, paste(signif(k, 6), collapse = ", "))
    } else v
  }) |> paste(collapse = " + ")
}

# ---- Poisson con varianza robusta: RP cruda y ajustada; DR por estandarización ----
ajustar_rp <- function(df, y, set, expo = "PSICO", rd = TRUE) {
  df <- df[complete.cases(df[, c(y, expo, vars_de(set))]), , drop = FALSE]
  r10 <- aplicar_regla10(df, y, set); df <- r10$df
  f_c <- as.formula(paste(y, "~", expo))
  f_a <- as.formula(paste(y, "~", expo, "+", rhs_set(df, set)))
  m_c <- glm(f_c, family = poisson(link = "log"), data = df)
  m_a <- glm(f_a, family = poisson(link = "log"), data = df)
  co <- function(m) {
    b <- coef(m)[paste0(expo, "SI")]; se <- sqrt(diag(sandwich::vcovHC(m, type = "HC0")))[paste0(expo, "SI")]
    c(exp(b), exp(b - 1.96 * se), exp(b + 1.96 * se))
  }
  cc <- co(m_c); ca <- co(m_a)
  rdv <- c(NA, NA, NA)
  if (rd) {
    ac <- avg_comparisons(m_a, variables = expo, vcov = "HC0", type = "response")
    rdv <- 100 * c(ac$estimate, ac$conf.low, ac$conf.high)
  }
  g <- df[[expo]] == "SI"
  tibble(N = nrow(df),
         n_si = sum(df[[y]][g] == 1), N_si = sum(g), n_no = sum(df[[y]][!g] == 1), N_no = sum(!g),
         RP_cruda = cc[1], RP_cruda_li = cc[2], RP_cruda_ls = cc[3],
         RP_aj = ca[1], RP_aj_li = ca[2], RP_aj_ls = ca[3],
         DR_aj = rdv[1], DR_aj_li = rdv[2], DR_aj_ls = rdv[3],
         parametros = length(coef(m_a)), eventos = sum(df[[y]] == 1),
         EPV = sum(df[[y]] == 1) / (length(coef(m_a)) - 1),
         convergio = m_a$converged && m_c$converged, iter = m_a$iter,
         max_ajustado = max(fitted(m_a)), n_ajustado_gt1 = sum(fitted(m_a) > 1),
         regla10 = r10$log, formula = deparse1(f_a))
}

# ---- Dosis: SESIONES (0–6+) con rcs de 3 nodos; RP(s) frente a 0 sesiones ----
dosis_rcs <- function(df, y, set) {
  df <- df |> mutate(SES6 = pmin(SESIONES, 6))
  df <- df[complete.cases(df[, c(y, "SES6", vars_de(set))]), , drop = FALSE]
  df <- aplicar_regla10(df, y, set)$df
  k <- Hmisc::rcspline.eval(df$SES6, nk = 3, knots.only = TRUE)
  f <- as.formula(paste(y, "~ rcs(SES6, c(", paste(k, collapse = ", "), ")) +", rhs_set(df, set)))
  m <- glm(f, family = poisson(link = "log"), data = df)
  V <- sandwich::vcovHC(m, type = "HC0")
  bas <- function(s) { b <- Hmisc::rcspline.eval(s, knots = k, inclx = TRUE); colnames(b) <- NULL; b }
  idx <- grep("SES6", names(coef(m)))
  s <- 0:6; X <- bas(s); X0 <- bas(0)
  D <- sweep(X, 2, X0)
  est <- as.vector(D %*% coef(m)[idx]); se <- sqrt(rowSums((D %*% V[idx, idx]) * D))
  # prueba global de no asociación (Wald, 2 gl) y de no linealidad (1 gl)
  b <- coef(m)[idx]; Vi <- V[idx, idx]
  w_glob <- as.numeric(t(b) %*% solve(Vi) %*% b); w_nl <- as.numeric(b[2]^2 / Vi[2, 2])
  list(curva = tibble(SESIONES = s, RP = exp(est), li = exp(est - 1.96 * se), ls = exp(est + 1.96 * se)),
       nodos = k, N = nrow(df), eventos = sum(df[[y]] == 1),
       p_global = pchisq(w_glob, 2, lower.tail = FALSE), p_nolineal = pchisq(w_nl, 1, lower.tail = FALSE),
       hist = count(df, SESIONES = SES6))
}

# ---- DOCX ------------------------------------------------------------------
ft <- function(df, cap, size = 8) {
  flextable(as.data.frame(df)) |> fontsize(size = size, part = "all") |>
    font(fontname = "Calibri", part = "all") |> bold(part = "header") |>
    bg(part = "header", bg = "#E7ECF2") |> padding(padding = 2, part = "all") |>
    set_caption(cap) |> autofit() |> fit_to_width(max_width = 6.7)
}
nuevo_doc <- function() {
  e <- new.env()
  e$doc <- read_docx()
  e$H1 <- function(x) e$doc <- body_add_par(e$doc, x, style = "heading 1")
  e$H2 <- function(x) e$doc <- body_add_par(e$doc, x, style = "heading 2")
  e$P  <- function(...) e$doc <- body_add_par(e$doc, paste0(...), style = "Normal")
  e$Bl <- function(...) e$doc <- body_add_par(e$doc, paste0("• ", ...), style = "Normal")
  e$TB <- function(df, cap, size = 8) { e$doc <- body_add_flextable(e$doc, ft(df, cap, size)); e$P("") }
  e$IMG <- function(f, w = 6.5, h = 5) { e$doc <- body_add_img(e$doc, f, width = w, height = h); e$P("") }
  e
}
log_cambio <- function(lineas) cat(c(sprintf("## %s", format(Sys.time(), "%Y-%m-%d %H:%M")), lineas, ""),
                                   file = "bases_derivadas/LOG_CAMBIOS.md", sep = "\n", append = TRUE)

# ---- Desenlaces excluidos de las tablas de resultados (decisión del investigador) ----
EXCL_DESENLACES <- c("Reanimación neonatal")
NOTA_REANIM <- "Reanimación neonatal: excluida por registro implausible (16,6–22,8 % frente a Apgar < 7 de 1,3–1,6 %)."

# ---- Formato de celdas numéricas (Tabla 1): miles con punto, decimales con coma ----
fmt_cell <- function(x) {
  x <- gsub("\\[\\s*([0-9.]+),\\s*([0-9.]+)\\s*\\]", "[\\1–\\2]", x)
  stringr::str_replace_all(x, "\\d+(?:\\.\\d+)?", function(m) vapply(m, function(z) {
    nd <- if (grepl(".", z, fixed = TRUE)) nchar(sub("^\\d+\\.", "", z)) else 0L
    formatC(as.numeric(z), format = "f", digits = nd, big.mark = ".", decimal.mark = ",")
  }, character(1)))
}

# ---- Formato numérico único de presentación (se calcula sin redondear) ----------
# RP, IC, ICr, valor E: 2 | SMD: 2 | prob. posteriores: 2 | %: 1 | DR/100: 1
# media/DE de edad y EG: 1 | mediana [RIC] de controles: 0 | umbrales tipping: 1
# R-hat: 3 | ESS: entero | coma decimal y punto de miles
f_rp    <- function(x) dec(x, 2)
f_smd   <- function(x) dec(x, 2)
f_dr    <- function(x) dec(x, 1)
f_um    <- function(x) dec(x, 1)
f_rhat  <- function(x) dec(x, 3)
f_ess   <- function(x) fmtn(x)
f_pct   <- function(x) pct(x, 1)
f_prob  <- function(x) ifelse(round(x, 2) >= 1 & x < 1, "> 0,99", ifelse(round(x, 2) <= 0 & x > 0, "< 0,01", dec(x, 2)))
f_p     <- function(p) ifelse(p < 0.001, "< 0,001", paste("=", dec(p, 3)))   # p-valores (no cubiertos por la norma)
