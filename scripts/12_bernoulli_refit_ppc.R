# Reproduce the Bernoulli fit and generate the two requested English figures.
suppressPackageStartupMessages({
  library(brms)
  library(posterior)
  library(ggplot2)
})
Sys.setenv(TZ = "America/Guayaquil")

fit <- readRDS("bases_derivadas/brms_cesarea_P2.rds")
sampler <- fit$fit@sim
data <- fit$data
frequentist <- readRDS("bases_derivadas/RESULTADOS_04_MODELOS.rds")$res
primary <- subset(frequentist, Variable == "CESAREA" & Población == "P2")
summarize_pr <- function(pr) c(
  median = median(pr), lower_95 = unname(quantile(pr, .025)),
  upper_95 = unname(quantile(pr, .975)), p_below_0_90 = mean(pr < .90), p_below_1 = mean(pr < 1)
)
diagnostics <- function(model) {
  draws <- summarise_draws(as_draws_df(model), "rhat", "ess_bulk", "ess_tail")
  sampler_params <- nuts_params(model)
  c(max_rhat = max(draws$rhat, na.rm = TRUE), min_bulk_ess = min(draws$ess_bulk, na.rm = TRUE),
    min_tail_ess = min(draws$ess_tail, na.rm = TRUE),
    divergences = sum(sampler_params$Value[sampler_params$Parameter == "divergent__"]))
}
exposure_prior <- "normal(0, 0.35)"
other_prior <- "normal(0, 1)"
intercept_prior <- "student_t(3, 0, 2.5)"
priors <- prior_summary(fit)
b_priors <- subset(priors, class == "b")
poisson_n <- nobs(fit)
poisson_seeds <- unique(vapply(fit$fit@stan_args, function(x) as.integer(x$seed), integer(1)))
print(prior_summary(fit))
print(data.frame(nobs = poisson_n, seed = poisson_seeds, chains = sampler$chains,
                 iterations = sampler$iter, warmup = sampler$warmup))
stopifnot("Poisson nobs and seed" = poisson_n == 17612L && identical(poisson_seeds, 20184L),
          "Bernoulli sampler controls match Poisson" =
            fit$fit@stan_args[[1]]$control$adapt_delta == 0.8 &&
            fit$fit@stan_args[[1]]$control$max_treedepth == 10)
stopifnot(
  "The saved model was fit by brms with CmdStanR" = inherits(fit, "brmsfit") && fit$backend == "cmdstanr",
  "Poisson likelihood with log link" = fit$family$family == "poisson" && fit$family$link == "log",
  "Four chains, 2,000 iterations, 1,000 warmup, no thinning" =
    sampler$chains == 4 && sampler$iter == 2000 && sampler$warmup == 1000 && sampler$thin == 1,
  "Normal(0, 0.35) prior for exposure" = identical(b_priors$prior[b_priors$coef == "PSICOSI"], exposure_prior),
  "Normal(0, 1) prior for all other coefficients" =
    identical(b_priors$prior[b_priors$coef == ""], other_prior) &&
    all(b_priors$prior[nzchar(b_priors$coef) & b_priors$coef != "PSICOSI"] %in% c("", other_prior)) &&
    setequal(b_priors$coef[nzchar(b_priors$coef)], setdiff(rownames(fixef(fit)), "Intercept")),
  "Student-t(3, 0, 2.5) intercept prior" = identical(priors$prior[priors$class == "Intercept"], intercept_prior),
  "P2 comprises the 17,612 complete cases with binary cesarean outcomes" =
    nrow(primary) == 1 && primary$N == 17612 && nrow(data) == primary$N &&
    all(complete.cases(data)) && all(data$CESAREA %in% 0:1) && identical(levels(data$PSICO), c("NO", "SI"))
)
poisson_pr <- summarize_pr(exp(as_draws_df(fit)$b_PSICOSI))
poisson_diag <- diagnostics(fit)
groups <- split(seq_len(nrow(data)), data$PSICO)
observed_n <- vapply(groups, length, integer(1))
observed_events <- vapply(groups, function(i) sum(data$CESAREA[i] == 1), integer(1))
observed_prop <- observed_events / observed_n

message("Fitting the separate Bernoulli sensitivity model.")
sampler_control <- fit$fit@stan_args[[1]]$control
bernoulli <- brm(formula(fit)$formula, data = data, family = bernoulli(link = "logit"),
                 prior = c(prior(normal(0, 0.35), class = b, coef = PSICOSI),
                           prior(normal(0, 1), class = b),
                           prior(student_t(3, 0, 2.5), class = Intercept)),
                 backend = "cmdstanr", chains = 4, iter = 2000, warmup = 1000, cores = 4,
                 seed = 20184, control = sampler_control, refresh = 250)
stopifnot(bernoulli$family$family == "bernoulli", bernoulli$family$link == "logit")
bernoulli_diag <- diagnostics(bernoulli)

# Marginal standardization over the same complete cases, preserving draw IDs.
unexposed <- exposed <- data
unexposed$PSICO[] <- "NO"
exposed$PSICO[] <- "SI"
ids <- seq_len(ndraws(as_draws_array(bernoulli)))
risk <- function(newdata) {
  batches <- split(ids, ceiling(ids / 100L))
  unlist(lapply(batches, function(id) {
    rowMeans(posterior_epred(bernoulli, newdata = newdata, draw_ids = id))
  }), use.names = FALSE)
}
risk_no <- risk(unexposed)
risk_yes <- risk(exposed)
standardized_pr <- risk_yes / risk_no
stopifnot(length(standardized_pr) == 4000L, all(is.finite(standardized_pr)),
          all(risk_no > 0 & risk_no <= 1), all(risk_yes > 0 & risk_yes <= 1))
bernoulli_pr <- summarize_pr(standardized_pr)

reported <- c(median = .8595, lower_95 = .7924, upper_95 = .9288, p_below_0_90 = .87325,
              max_rhat = 1.003, min_bulk_ess = 1727, divergences = 0)
reproduced <- c(bernoulli_pr, bernoulli_diag)[names(reported)]
comparison <- data.frame(metric = names(reported), reported = unname(reported),
                         reproduced = unname(reproduced), difference = unname(reproduced - reported))
print(comparison, row.names = FALSE, digits = 9)
stopifnot(
  "Bernoulli PR and 95% CrI within 0.005 of the reported values" =
    all(abs(comparison$difference[1:3]) <= .005),
  "Bernoulli P(PR < 0.90) within 0.01 of the reported value" =
    abs(comparison$difference[4]) <= .01
)
fit_path <- "bases_derivadas/brms_bernoulli_P2.rds"
saveRDS(bernoulli, fit_path)

previous_method <- "mean(y_rep >= 1), scripts/11_figureS2_ppc_EN.R:79 and :156"
stopifnot(all(observed_events == c(596, 2579)), all(observed_n == c(2904, 14708)),
          all(round(100 * observed_prop, 1) == c(20.5, 17.5)),
          identical(bernoulli$data$CESAREA, data$CESAREA), identical(bernoulli$data$PSICO, data$PSICO))

# Aggregate over all posterior draws without retaining a dense draw-by-record matrix.
poisson_ids <- seq_len(ndraws(as_draws_array(fit)))
mu_sum <- numeric(poisson_n)
mu_gt_1 <- 0
mu_total <- 0
for (id in split(poisson_ids, ceiling(poisson_ids / 100L))) {
  mu <- posterior_epred(fit, draw_ids = id)
  stopifnot(identical(dim(mu), c(length(id), poisson_n)), all(is.finite(mu)))
  mu_sum <- mu_sum + colSums(mu)
  mu_gt_1 <- mu_gt_1 + sum(mu > 1)
  mu_total <- mu_total + length(mu)
}
stopifnot(mu_total == length(poisson_ids) * poisson_n)
mu_posterior_mean <- mu_sum / length(poisson_ids)
mu_metrics <- c(records = poisson_n, posterior_draws = length(poisson_ids),
                n_mean_mu_gt_1 = sum(mu_posterior_mean > 1),
                percent_mean_mu_gt_1 = 100 * mean(mu_posterior_mean > 1),
                max_mean_mu = max(mu_posterior_mean),
                n_draw_record_mu_gt_1 = mu_gt_1, n_draw_record_predictions = mu_total,
                percent_draw_record_mu_gt_1 = 100 * mu_gt_1 / mu_total)

set.seed(20184)
n_replicates <- 1000L
replicated <- posterior_predict(bernoulli, ndraws = n_replicates)
stopifnot(identical(dim(replicated), c(n_replicates, poisson_n)), all(replicated %in% 0:1))
group_labels <- c(NO = "No recorded psychoprophylaxis (0 sessions)",
                  SI = "Recorded psychoprophylaxis (≥1 session)")
ppc <- lapply(groups, function(i) rowMeans(replicated[, i, drop = FALSE] == 1))
ppc_summary <- do.call(rbind, lapply(names(ppc), function(group) {
  proportion <- ppc[[group]]
  data.frame(group = unname(group_labels[group]), n = unname(observed_n[group]),
             observed_events = unname(observed_events[group]),
             observed_proportion = unname(observed_prop[group]),
             median_replicated = median(proportion), lower_95 = unname(quantile(proportion, .025)),
             upper_95 = unname(quantile(proportion, .975)),
             posterior_predictive_p = mean(proportion >= observed_prop[[group]]))
}))
row.names(ppc_summary) <- NULL

metric_rows <- function(section, metrics, group = NA_character_) {
  data.frame(section = section, group = group, metric = names(metrics),
             value = as.character(unname(metrics)), reported = NA_real_, difference = NA_real_)
}
checks <- c(prior_exposure = exposure_prior, nobs = poisson_n, seed = poisson_seeds,
            chains = sampler$chains, iterations = sampler$iter, warmup = sampler$warmup,
            backend = fit$backend, family = fit$family$family, link = fit$family$link,
            adapt_delta = sampler_control$adapt_delta, max_treedepth = sampler_control$max_treedepth)
prior_table <- as.data.frame(prior_summary(fit))
prior_keys <- ifelse(nzchar(prior_table$coef), paste(prior_table$class, prior_table$coef), prior_table$class)
prior_text <- ifelse(nzchar(prior_table$prior), prior_table$prior, paste0(other_prior, " (class b default)"))
comparison_rows <- metric_rows("Bernoulli reproducibility", reproduced)
comparison_rows$reported <- comparison$reported
comparison_rows$difference <- comparison$difference
csv <- rbind(
  metric_rows("Poisson verification", checks),
  metric_rows("Poisson prior_summary()", setNames(prior_text, prior_keys)),
  comparison_rows,
  metric_rows("Previous Poisson PPC", c(replicated_proportion = previous_method)),
  metric_rows("Poisson posterior mu", mu_metrics),
  metric_rows("Bernoulli PPC settings", c(seed = 20184, replicates = n_replicates)),
  do.call(rbind, lapply(seq_len(nrow(ppc_summary)), function(i) {
    metric_rows("Bernoulli PPC", unlist(ppc_summary[i, -1], use.names = TRUE), ppc_summary$group[i])
  }))
)
print(csv[csv$section != "Poisson prior_summary()", ], row.names = FALSE)
print(ppc_summary, row.names = FALSE, digits = 8)

plot_data <- do.call(rbind, lapply(names(groups), function(group) {
  data.frame(group = group_labels[[group]], proportion = ppc[[group]])
}))
observed_plot <- data.frame(group = unname(group_labels), proportion = unname(observed_prop))
plot_data$group <- factor(plot_data$group, levels = group_labels)
observed_plot$group <- factor(observed_plot$group, levels = group_labels)
figure <- ggplot(plot_data, aes(proportion)) +
  geom_histogram(aes(fill = "Replicated proportion"), binwidth = 0.0025, boundary = 0, alpha = 0.58) +
  geom_vline(data = observed_plot, aes(xintercept = proportion, colour = "Observed proportion"),
             linewidth = 0.8) +
  facet_wrap(vars(group), nrow = 2) +
  scale_x_continuous(labels = scales::label_percent(accuracy = 1, decimal.mark = ".")) +
  scale_fill_manual(NULL, values = c("Replicated proportion" = "#0072B2")) +
  scale_colour_manual(NULL, values = c("Observed proportion" = "#9B3C00")) +
  guides(fill = guide_legend(order = 1), colour = guide_legend(order = 2)) +
  labs(x = "Proportion of cesarean deliveries", y = "Posterior predictive replicates") +
  theme_minimal(base_family = "Arial", base_size = 9) +
  theme(
    text = element_text(colour = "#222222"),
    axis.text = element_text(size = 8.5, colour = "#222222"),
    strip.text = element_text(size = 9, face = "bold", hjust = 0),
    legend.position = "bottom",
    legend.text = element_text(size = 8.5),
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank(),
    axis.line.x = element_line(colour = "#555555", linewidth = 0.25),
    plot.margin = margin(7, 11, 5, 10),
    plot.background = element_rect(fill = "white", colour = NA)
  )

# Reuse the original Figure 1 drawing and coordinates. Only replace label text;
# evaluate the source before its export block so no original files are written.
flow_source <- readLines("scripts/07_figura1_flujo.R")
export_start <- which(startsWith(flow_source, "# Preparar los tres formatos"))
stopifnot(length(export_start) == 1L)
flow_source <- flow_source[seq_len(export_start - 1L)]
replacements <- c(
  "documented childbirth preparation" = "recorded psychoprophylaxis",
  "Documented childbirth preparation" = "Recorded psychoprophylaxis",
  "Documented prior cesarean delivery" = "Recorded prior cesarean delivery",
  "documented prior cesarean delivery" = "recorded prior cesarean delivery",
  "Early mother–infant bonding" = "Early skin-to-skin contact"
)
for (label in names(replacements)) {
  stopifnot(any(grepl(label, flow_source, fixed = TRUE)))
  flow_source <- gsub(label, replacements[[label]], flow_source, fixed = TRUE)
}
flow <- new.env()
eval(parse(text = flow_source), envir = flow)

temp_dir <- tempfile("figure12-")
dir.create(temp_dir)
export <- function(stem, width, height, draw) {
  path <- file.path(temp_dir, stem)
  render <- function(device, ...) {
    device(...)
    on.exit(dev.off())
    draw()
  }
  svg_file <- paste0(path, ".svg")
  render(svg, filename = svg_file, width = width / 2.54, height = height / 2.54, bg = "white")
  lines <- readLines(svg_file)
  root <- which(startsWith(lines, "<svg "))
  stopifnot(length(root) == 1L)
  lines[root] <- sub('width="[0-9.]+" height="[0-9.]+"',
                     sprintf('width="%gcm" height="%gcm"', width, height), lines[root])
  writeLines(lines, svg_file)
  render(tiff, filename = paste0(path, ".tiff"), width = width, height = height, units = "cm",
         res = 600, compression = "lzw", type = "cairo", bg = "white")
}
export("FigureS2_ppc_bernoulli_EN", 17, 12.5, function() print(figure))
export("Figure1_flow_EN", flow$ancho, flow$alto, flow$dibujar)
dir.create("figures", showWarnings = FALSE)
dir.create("productos/csv", recursive = TRUE, showWarnings = FALSE)
outputs <- list.files(temp_dir, full.names = TRUE)
stopifnot(length(outputs) == 4L, all(file.copy(outputs, "figures", overwrite = TRUE)))
csv_path <- "productos/csv/12_ppc_bernoulli.csv"
write.csv(csv, csv_path, row.names = FALSE, na = "")
cat("Archivos creados:\n",
    paste(c(fit_path, csv_path, file.path("figures", basename(outputs))), collapse = "\n"), "\n", sep = "")
