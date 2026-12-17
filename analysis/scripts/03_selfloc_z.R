# =============================================================================
# 03_selfloc_z.R : auto-localisation transformee en scores z
# (z par participant et par vitesse de balle)
# =============================================================================
source(here::here("analysis", "functions", "01_import_nettoyage.R"), local = TRUE,
       encoding = "UTF-8")

# ---- Transformation -------------------------------------------------------------
FBI_pilote_z <- FBI_pilote %>%
  dplyr::filter(!is.na(selfloc)) %>%
  dplyr::group_by(participants, ball_velocity) %>%
  dplyr::mutate(selfloc_z = as.numeric(scale(selfloc))) %>%
  dplyr::ungroup()

n_nan <- sum(is.na(FBI_pilote_z$selfloc_z))
if (n_nan > 0) {
  warning(n_nan, " valeurs z non calculables (groupe avec un seul essai ou variance nulle)")
}

print(psych::describe(FBI_pilote_z$selfloc_z))
print(describe_by_sync(FBI_pilote_z, "selfloc_z"))

col_mean   <- mean(FBI_pilote_z$selfloc_z, na.rm = TRUE)
col_median <- stats::median(FBI_pilote_z$selfloc_z, na.rm = TRUE)
distrib_selfloc_z <- ggplot(FBI_pilote_z, aes(x = selfloc_z)) +
  geom_histogram(aes(y = after_stat(density)), bins = 30, fill = "purple4", color = "white") +
  geom_density(fill = "grey", alpha = 0.5) +
  geom_vline(xintercept = col_mean,   linetype = "dashed",  color = "turquoise", linewidth = 1) +
  geom_vline(xintercept = col_median, linetype = "dotdash", color = "red",       linewidth = 1) +
  labs(title = "Distribution of z transformed self location", x = "Value", y = "Density") +
  theme_minimal()
print(distrib_selfloc_z)
save_fig(distrib_selfloc_z, "distribution_selfloc_z", width = 8, height = 6)

# ---- ANOVA a mesures repetees + post hoc ------------------------------------
res_selfloc_z <- run_rm_analysis(FBI_pilote_z, "selfloc_z")
print_rm(res_selfloc_z)
export_rm_results(res_selfloc_z, "selfloc_z")

# ---- Figures --------------------------------------------------------------------
z_selfloc <- plot_group_line(
  FBI_pilote_z, "selfloc_z",
  ylab = "Z transformed Self Location (mean \u00b1 SD)",
  color = "cyan3", ylim = c(-2, 2), point_size = 1.5
)
print(z_selfloc)
save_fig(z_selfloc, "z_selfloc")

z_selfloc_speed <- plot_group_line(
  subset(FBI_pilote_z, !is.na(ball_velocity)), "selfloc_z",
  ylab = "Z transformed Self Location (mean \u00b1 SD)",
  color = "ball_velocity", ylim = c(-2, 2), point_size = 1.5,
  text_size = c(14, 18), legend_inside = TRUE
) +
  scale_y_continuous(breaks = seq(-2, 2, by = 1), labels = scales::comma) +
  labs(color = "Ball velocity")
print(z_selfloc_speed)
save_fig(z_selfloc_speed, "z_selfloc_speed")

indiv_selfloc_z <- plot_indiv_facets(FBI_pilote_z, "selfloc_z", ylab = "Self Location", err = "se")
print(indiv_selfloc_z)
save_fig(indiv_selfloc_z, "indiv_selfloc_z", width = 8, height = 8)

indiv_z_sync_speed <- plot_indiv_facets(
  subset(FBI_pilote_z, !is.na(selfloc_z)), "selfloc_z", group = "ball_velocity",
  ylab = "Z Self Location", err = "sd", legend_title = "Ball velocity"
)
print(indiv_z_sync_speed)
save_fig(indiv_z_sync_speed, "indiv_z_sync_speed")
