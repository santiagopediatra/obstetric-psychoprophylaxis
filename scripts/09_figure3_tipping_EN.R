# Recompute the nulliparity sensitivity grid from the saved primary model.
library(ggplot2)
library(patchwork)
Sys.setenv(TZ = "America/Guayaquil")

models <- readRDS("bases_derivadas/RESULTADOS_04_MODELOS.rds")
primary <- subset(models$res, Variable == "CESAREA" & Población == "P2")
stopifnot("Primary model sample size" = nrow(primary) == 1L && primary$N == 17612L,
          "Exposure groups sum to the analytic sample" = primary$N_si + primary$N_no == primary$N)
observed <- unlist(primary[c("RP_aj", "RP_aj_li", "RP_aj_ls")], use.names = FALSE)
exposed_weight <- primary$N_si / primary$N

# Match the original sensitivity analysis using the project's Vogel Figure 2
# transcription. Retain full precision internally (reported RR 2.45, prevalence 53.0%).
vogel <- read.csv("parametros/vogel2015_robson.csv")
stopifnot("Vogel transcription includes Robson groups 1–4" =
            identical(sort(as.integer(vogel$robson_grupo)), 1:4))
nulliparous <- subset(vogel, robson_grupo %in% 1:2)
multiparous <- subset(vogel, robson_grupo %in% 3:4)
cesarean_rate <- function(group) weighted.mean(group$cesarea_pct / 100, group$tamano_pct)
rr_nulliparity <- cesarean_rate(nulliparous) / cesarean_rate(multiparous)
prevalence <- sum(nulliparous$tamano_pct) / sum(vogel$tamano_pct)
stopifnot("Reported external inputs" = round(rr_nulliparity, 2) == 2.45 &&
            round(100 * prevalence, 1) == 53.0)

grid <- data.frame(delta_pp = (-400:400) / 10)
grid$nulliparity_unexposed <- prevalence - exposed_weight * grid$delta_pp / 100
grid$nulliparity_exposed <- grid$nulliparity_unexposed + grid$delta_pp / 100
valid <- with(grid, nulliparity_unexposed >= 0 & nulliparity_unexposed <= 1 &
               nulliparity_exposed >= 0 & nulliparity_exposed <= 1)
excluded <- grid$delta_pp[!valid]
message(if (length(excluded)) {
  paste("Excluded infeasible differences (percentage points):", paste(excluded, collapse = ", "))
} else "No differences excluded for infeasible nulliparity prevalence.")
grid <- grid[valid, ]
group_prevalence <- as.matrix(grid[c("nulliparity_unexposed", "nulliparity_exposed")])
stopifnot("Both prevalences are in [0, 1] at every plotted difference" =
            all(group_prevalence >= 0 & group_prevalence <= 1))
grid$bias_factor <- with(grid, (1 + nulliparity_exposed * (rr_nulliparity - 1)) /
                              (1 + nulliparity_unexposed * (rr_nulliparity - 1)))
grid$adjusted_pr_corrected <- observed[1] / grid$bias_factor
grid$ci95_lower_corrected <- observed[2] / grid$bias_factor
grid$ci95_upper_corrected <- observed[3] / grid$bias_factor
grid$analytic_n <- primary$N
grid$nulliparity_cesarean_rr <- rr_nulliparity
grid$nulliparity_overall <- prevalence
grid$exposed_fraction <- exposed_weight

at_zero <- unlist(grid[grid$delta_pp == 0,
                        c("adjusted_pr_corrected", "ci95_lower_corrected", "ci95_upper_corrected")],
                  use.names = FALSE)
stopifnot("Delta = 0 reproduces the unrounded primary estimate and interval" =
            identical(at_zero, observed),
          "Delta = 0 reports 0.86 (0.79–0.93)" =
            identical(round(at_zero, 2), c(0.86, 0.79, 0.93)))

# On the 0.1-pp grid, use the first threshold reached moving left from zero.
on_left <- grid$delta_pp <= 0
ci_tip <- max(grid$delta_pp[on_left & grid$ci95_lower_corrected <= 1 &
                             grid$ci95_upper_corrected >= 1])
pr_tip <- max(grid$delta_pp[on_left & grid$adjusted_pr_corrected >= 1])
stopifnot("Grid tipping point for the CI is -9.4 pp" = ci_tip == -9.4,
          "Grid tipping point for the corrected PR is -20.0 pp" = pr_tip == -20.0)
message(sprintf("Tipping points: CI includes 1 at %.1f pp; corrected PR reaches 1 at %.1f pp.",
                ci_tip, pr_tip))

font <- "Arial"
blue <- "#0072B2"
orange <- "#AA4500"
y_top <- max(grid$ci95_upper_corrected)
tips <- data.frame(
  delta = c(pr_tip, ci_tip),
  y = y_top + c(0.065, 0.025),
  label = sprintf("Δ = −%.1f pp: %s", abs(c(pr_tip, ci_tip)),
                  c("corrected PR = 1", "95% CI includes 1"))
)
pp_labels <- function(x) ifelse(x < 0, paste0("−", abs(x)), ifelse(x > 0, paste0("+", x), "0"))
plot <- ggplot(grid, aes(delta_pp, adjusted_pr_corrected)) +
  geom_ribbon(aes(ymin = ci95_lower_corrected, ymax = ci95_upper_corrected),
              fill = blue, alpha = 0.25) +
  geom_hline(yintercept = 1, colour = "#333333", linetype = "dashed", linewidth = 0.40) +
  geom_hline(yintercept = observed[1], colour = "#656565", linetype = "dotted", linewidth = 0.50) +
  geom_segment(data = tips, aes(x = delta, xend = delta, y = -Inf, yend = y),
               inherit.aes = FALSE, colour = orange, linewidth = 0.42) +
  geom_line(colour = blue, linewidth = 0.75) +
  geom_text(data = tips, aes(x = delta + 1, y = y, label = label),
            inherit.aes = FALSE, family = font, size = 8.5 / .pt, colour = orange, hjust = 0) +
  scale_x_continuous(breaks = seq(-40, 40, 10), labels = pp_labels,
                     limits = c(-40, 40), expand = expansion(mult = 0)) +
  scale_y_continuous(breaks = seq(0.6, 1.4, 0.1), expand = expansion(mult = c(0.045, 0.07))) +
  labs(x = paste("Hypothetical difference in nulliparity prevalence,",
                 "exposed minus unexposed (percentage points)", sep = "\n"),
       y = "Adjusted PR corrected for\nunmeasured confounding") +
  theme_minimal(base_size = 9, base_family = font) +
  theme(
    axis.text = element_text(size = 8.5, colour = "#222222"),
    axis.title = element_text(colour = "#222222"),
    axis.title.x = element_text(margin = margin(t = 7)),
    axis.title.y = element_text(margin = margin(r = 8)),
    axis.line = element_line(colour = "#555555", linewidth = 0.25),
    axis.ticks = element_line(colour = "#555555", linewidth = 0.25),
    panel.grid.minor = element_blank(),
    panel.grid.major = element_line(colour = "#E8E8E8", linewidth = 0.25),
    plot.background = element_rect(fill = "white", colour = NA),
    plot.margin = margin(6, 16, 2, 8)
  )
direction <- grid::textGrob(
  c("← Lower prevalence in exposed", "Higher prevalence in exposed →"),
  x = grid::unit(c(0.14, 0.96), "npc"), hjust = c(0, 1),
  gp = grid::gpar(fontfamily = font, fontsize = 8.5, col = "#333333")
)
figure <- plot / wrap_elements(full = direction) + plot_layout(heights = c(1, 0.055))

width_cm <- 17
height_cm <- 12.2
stem <- "Figure3_tipping_EN"
temp_dir <- tempfile("figure3-")
dir.create(temp_dir)
export <- function(extension, device, ...) {
  file <- file.path(temp_dir, paste0(stem, ".", extension))
  device(file, ...)
  on.exit(grDevices::dev.off())
  print(figure)
}
export("svg", grDevices::svg, width = width_cm / 2.54, height = height_cm / 2.54, bg = "white")
svg_file <- file.path(temp_dir, paste0(stem, ".svg"))
svg <- readLines(svg_file)
root <- which(startsWith(svg, "<svg "))
stopifnot(length(root) == 1L)
svg[root] <- sub('width="[0-9.]+" height="[0-9.]+"',
                 sprintf('width="%gcm" height="%gcm"', width_cm, height_cm), svg[root])
writeLines(svg, svg_file)
export("tiff", grDevices::tiff, width = width_cm, height = height_cm, units = "cm", res = 600,
       compression = "lzw", type = "cairo", bg = "white")
export("png", grDevices::png, width = width_cm, height = height_cm, units = "cm", res = 600,
       type = "cairo", bg = "white")

dir.create("productos/figuras", recursive = TRUE, showWarnings = FALSE)
dir.create("productos/csv", recursive = TRUE, showWarnings = FALSE)
stopifnot(all(file.copy(list.files(temp_dir, full.names = TRUE), "productos/figuras", overwrite = TRUE)))
write.csv(grid, "productos/csv/09_figure3_tipping_EN.csv", row.names = FALSE)
writeLines(capture.output(sessionInfo()), "productos/sessionInfo_09_figure3_tipping_EN.txt")
