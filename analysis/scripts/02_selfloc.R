# =============================================================================
# 02_selfloc.R : effet de l'asynchronie sur l'auto-localisation (selfloc)
# =============================================================================
source(here::here("analysis", "functions", "01_import_nettoyage.R"), local = TRUE,
       encoding = "UTF-8")

# ---- Descriptifs ------------------------------------------------------------
descriptives_selfloc <- describe_by_sync(FBI_pilote, "selfloc")
print(descriptives_selfloc)
print(psych::describe(FBI_pilote$selfloc))

col_mean   <- mean(FBI_pilote$selfloc, na.rm = TRUE)
col_median <- stats::median(FBI_pilote$selfloc, na.rm = TRUE)
distrib_selfloc <- ggplot(FBI_pilote, aes(x = selfloc)) +
  geom_histogram(aes(y = after_stat(density)), bins = 30, fill = "purple4", color = "white") +
  geom_density(fill = "grey", alpha = 0.5) +
  geom_vline(xintercept = col_mean,   linetype = "dashed",  color = "turquoise", linewidth = 1) +
  geom_vline(xintercept = col_median, linetype = "dotdash", color = "red",       linewidth = 1) +
  labs(title = "Distribution of selfloc", x = "Value", y = "Density") +
  theme_minimal()
print(distrib_selfloc)
save_fig(distrib_selfloc, "distribution_selfloc", width = 8, height = 6)

# ---- ANOVA a mesures repetees + post hoc ------------------------------------
res_selfloc <- run_rm_analysis(FBI_pilote, "selfloc")
print_rm(res_selfloc)
export_rm_results(res_selfloc, "selfloc")

# ---- Figures : effet de l'asynchronie ---------------------------------------
global_selfloc <- plot_group_line(
  subset(FBI_pilote, !is.na(selfloc)), "selfloc",
  ylab = "Self Location (mean \u00b1 SD)", ylim = c(0, 3)
)
print(global_selfloc)
save_fig(global_selfloc, "self_location_async")

indiv_selfloc <- plot_indiv_facets(FBI_pilote, "selfloc", ylab = "Self Location", err = "se")
print(indiv_selfloc)
save_fig(indiv_selfloc, "indiv1_selfloc", width = 8, height = 8)

# Presentation alternative : un graphique par participant, une couleur chacun
ids      <- levels(FBI_pilote$participants)
couleurs <- stats::setNames(scales::hue_pal()(length(ids)), ids)
plots_indiv <- purrr::map(stats::setNames(ids, ids), function(id) {
  ggplot(dplyr::filter(FBI_pilote, participants == id),
         aes(x = synchrony, y = selfloc, group = 1)) +
    stat_summary(fun = mean, geom = "point", size = 1.5, colour = couleurs[[id]]) +
    stat_summary(fun.data = ggpubr::mean_sd, geom = "errorbar", width = 0.2,
                 colour = couleurs[[id]]) +
    stat_summary(fun = mean, geom = "line", linewidth = 0.5, colour = couleurs[[id]]) +
    scale_x_discrete(expand = c(0.05, 0.05)) +
    coord_cartesian(ylim = c(-1.5, 3.5)) +
    labs(title = id) +
    theme_classic() +
    theme(axis.line = element_line(color = "grey35", linewidth = 0.5),
          legend.position = "none",
          axis.title = element_blank(),
          axis.text = element_text(size = 10),
          plot.title = element_text(size = 10, hjust = 0.5))
})
indiv2_selfloc <- patchwork::wrap_plots(plots_indiv, ncol = 3) +
  patchwork::plot_annotation(theme = theme(plot.margin = margin(5, 5, 5, 5))) &
  labs(x = "Synchrony", y = "Self Location (mean \u00b1 SD)")
print(indiv2_selfloc)
save_fig(indiv2_selfloc, "indiv2_selfloc", width = 8,
         height = max(6, ceiling(length(ids) / 3) * 1.8))

trial_plot <- ggplot(subset(FBI_pilote, !is.na(selfloc) & !is.na(Essai)),
                     aes(x = synchrony, y = selfloc, group = Essai, colour = Essai)) +
  stat_summary(fun = mean, geom = "point", size = 1) +
  stat_summary(fun.data = ggpubr::mean_sd, geom = "errorbar", width = 0.1, linewidth = 0.75) +
  stat_summary(fun = mean, geom = "line", linewidth = 0.5) +
  facet_wrap(~ participants) +
  labs(x = "Asynchrony Delay (ms)", y = "Self Location (mean \u00b1 SD)", colour = "Trial") +
  theme_minimal()
print(trial_plot)
save_fig(trial_plot, "trial_selfloc", width = 8, height = 8)

# ---- Asynchronie x vitesse de la balle ----------------------------------------
# ATTENTION : cette ANOVA/Tukey traite tous les essais comme independants
# (pas d'effet participant) : exploratoire uniquement. Pour une inference valide,
# utiliser un LMM avec interaction (voir 05_LMM_selfloc.R).
syncspeed <- stats::aov(selfloc ~ synchrony * ball_velocity, data = FBI_pilote)
print(summary(syncspeed))
print(stats::TukeyHSD(syncspeed, which = "synchrony:ball_velocity"))

syncball_plot <- plot_group_line(
  subset(FBI_pilote, !is.na(ball_velocity)), "selfloc",
  ylab = "Self Location (mean \u00b1 SD)", xlab = "Asynchrony delay (ms)",
  color = "ball_velocity", ylim = c(0, 3), point_size = 1.5, legend_inside = TRUE
) + labs(color = "Ball velocity")
print(syncball_plot)
save_fig(syncball_plot, "sync_speed_selfloc")

indiv_sync_speed <- plot_indiv_facets(
  subset(FBI_pilote, !is.na(selfloc)), "selfloc", group = "ball_velocity",
  ylab = "Self Location", err = "sd", legend_title = "Ball velocity"
)
print(indiv_sync_speed)
save_fig(indiv_sync_speed, "sync_speed_indiv")

trial_sync_speed <- ggplot(
  subset(FBI_pilote, !is.na(selfloc) & !is.na(Essai)),
  aes(x = synchrony, y = selfloc, colour = ball_velocity,
      group = interaction(Essai, ball_velocity))) +
  geom_line(linewidth = 0.5, alpha = 0.8) +
  geom_point(size = 1) +
  facet_wrap(~ participants) +
  labs(x = "Asynchrony delay (ms)", y = "Self Location", colour = "Ball Velocity") +
  theme_minimal()
print(trial_sync_speed)
save_fig(trial_sync_speed, "trial_sync_speed_indiv")

