# =============================================================================
# 08_forest_plots.R : forest plots des questionnaires Q1 a Q4
# -----------------------------------------------------------------------------
# Code repris de l'ancien script (deux versions : delais en lignes, puis
# questions en lignes). Seuls changements : `size` -> `linewidth` dans
# element_line() (ancienne syntaxe de ggplot2), et nom des fichiers.
# =============================================================================
source(here::here("analysis", "functions", "01_import_nettoyage.R"), local = TRUE,
       encoding = "UTF-8")

#############################################################################################################
# Forest plot : delais d'asynchronie (lignes) x questions (colonnes)
#############################################################################################################
q_cols <- c("Q1", "Q2", "Q3", "Q4")

# Intitules affiches en tete de colonne (dans le meme ordre que q_cols)
q_labels <- c(
  Q1 = "Q1: Identification to avatar",
  Q2 = "Q2: Avatar drifts towards body",
  Q3 = "Q3: Body drifts towards avatar",
  Q4 = "Q4: Location in virtual scene"
)

q_colors <- c(Q1 = "royalblue3", Q2 = "navyblue", Q3 = "dodgerblue4", Q4 = "slateblue")

err_type      <- "sd"         # "sd" = ecart type ; "se" = erreur standard
x_range       <- c(-2, 12)    # limites de l'axe (elargies pour ne pas tronquer les barres)
ref_line      <- 5            # ligne pointillee verticale (milieu de l'echelle 0-10)
wrap_width    <- 30           # nb de caracteres avant retour a la ligne des intitules
col_width     <- 2
unit_label    <- " ms"        # suffixe des delais ("" pour aucun)
connect_means <- TRUE         # relier les moyennes pour voir la progression

# ---- Moyenne et ecart type par delai x question -----------------------------
n_q <- length(q_cols)
n_d <- nlevels(FBI_pilote_Q$synchrony)

# Delais : 0 en haut, plus grand delai en bas
d_key <- tibble(
  synchrony = levels(FBI_pilote_Q$synchrony),
  d_index   = n_d:1,
  d_label   = paste0(synchrony, unit_label)
)

# Intitules des colonnes (retour a la ligne automatique)
split_2_lines <- function(x) {
  if (grepl("\n", x, fixed = TRUE)) return(x)
  sp <- gregexpr(" ", x, fixed = TRUE)[[1]]
  if (sp[1] == -1) return(x)
  pos <- sp[which.min(abs(sp - nchar(x) / 2))]
  paste0(substr(x, 1, pos - 1), "\n", substr(x, pos + 1, nchar(x)))
}
q_strip <- setNames(vapply(q_labels[q_cols], split_2_lines, character(1)), q_cols)

df_sum <- FBI_pilote_Q %>%
  dplyr::select(synchrony, all_of(q_cols)) %>%
  pivot_longer(all_of(q_cols), names_to = "question", values_to = "score") %>%
  group_by(question, synchrony) %>%
  dplyr::summarise(
    n    = sum(!is.na(score)),
    mean = mean(score, na.rm = TRUE),
    sd   = sd(score, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  dplyr::mutate(
    synchrony = as.character(synchrony),
    question  = factor(question, levels = q_cols),
    err   = if (err_type == "sd") sd else sd / sqrt(n),
    lower = mean - err,
    upper = mean + err
  ) %>%
  left_join(d_key, by = "synchrony")

# Bandes grises une ligne sur deux (le premier delai est gris)
bands <- d_key %>%
  dplyr::filter((n_d - d_index) %% 2 == 0) %>%
  dplyr::transmute(ymin = d_index - 0.5, ymax = d_index + 0.5)

# ---- Graphique ----------------------------------------------------------------
forest_Q <- ggplot(df_sum, aes(x = mean, y = d_index)) +
  geom_rect(data = bands, aes(xmin = -Inf, xmax = Inf, ymin = ymin, ymax = ymax),
            inherit.aes = FALSE, fill = "grey85") +
  geom_vline(xintercept = ref_line, linetype = "dotted", linewidth = 0.6) +
  { if (connect_means)
    geom_line(aes(colour = question), orientation = "y", linetype = "longdash",
              linewidth = 0.4, alpha = 0.7) } +
  geom_errorbar(aes(xmin = lower, xmax = upper, colour = question),
                orientation = "y", width = 0.25, linewidth = 0.8) +
  geom_point(aes(colour = question), size = 3.5) +
  scale_colour_manual(values = q_colors, guide = "none") +
  scale_y_continuous(breaks = d_key$d_index, labels = d_key$d_label,
                     limits = c(0.5, n_d + 0.5), expand = c(0, 0)) +
  scale_x_continuous(breaks = c(0, 5, 10)) +
  coord_cartesian(xlim = x_range) +
  facet_grid(. ~ question, labeller = labeller(question = q_strip)) +
  labs(
    x = paste0("Score (mean \u00b1 ", toupper(err_type), ")"),
    y = "Asynchrony delay"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    panel.grid      = element_blank(),
    axis.line.x     = element_line(colour = "black", linewidth = 0.2),
    axis.ticks.x    = element_line(colour = "black", linewidth = 0.2),
    axis.text       = element_text(colour = "black", size = 15),
    strip.text      = element_text(face = "bold", size = 17, lineheight = 0.95),
    panel.spacing.x = unit(1.2, "lines"),
    axis.title      = element_text(size = 17)
  )
print(forest_Q)

save_fig(forest_Q, "forest_plot_questions_FBI",
         width = col_width * n_q + 3, height = 0.7 * n_d + 2)

#############################################################################################################
# Forest plot : questions en lignes (vertical) x delais en colonnes (horizontal)
#############################################################################################################
q_labels <- c(
  Q1 = "Q1: Identification \nto avatar",
  Q2 = "Q2: Avatar drifts \ntowards body",
  Q3 = "Q3: Body drifts \ntowards avatar",
  Q4 = "Q4: Location in \nvirtual scene"
)

y_range <- c(-1, 11)   # limites ajustees pour l'axe des scores (Y)

# Indexation des delais de gauche a droite sur l'axe X
d_key <- tibble(
  synchrony = levels(FBI_pilote_Q$synchrony),
  d_index   = 1:n_d,
  d_label   = paste0(synchrony, unit_label)
)

df_sum <- FBI_pilote_Q %>%
  dplyr::select(synchrony, all_of(q_cols)) %>%
  pivot_longer(all_of(q_cols), names_to = "question", values_to = "score") %>%
  group_by(question, synchrony) %>%
  dplyr::summarise(
    n    = sum(!is.na(score)),
    mean = mean(score, na.rm = TRUE),
    sd   = sd(score, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  dplyr::mutate(
    synchrony = as.character(synchrony),
    question  = factor(question, levels = q_cols),
    err   = if (err_type == "sd") sd else sd / sqrt(n),
    lower = mean - err,
    upper = mean + err
  ) %>%
  left_join(d_key, by = "synchrony")

# Bandes grises verticales alternees pour chaque delai
bands <- d_key %>%
  dplyr::filter(d_index %% 2 == 1) %>%
  dplyr::transmute(xmin = d_index - 0.5, xmax = d_index + 0.5)

inv_forest_Q <- ggplot(df_sum, aes(x = d_index, y = mean)) +
  geom_rect(data = bands, aes(ymin = -Inf, ymax = Inf, xmin = xmin, xmax = xmax),
            inherit.aes = FALSE, fill = "grey85") +
  geom_hline(yintercept = ref_line, linetype = "dotted", linewidth = 0.6) +
  { if (connect_means)
    geom_line(aes(colour = question, group = question), linetype = "longdash",
              linewidth = 0.4, alpha = 0.7) } +
  geom_errorbar(aes(ymin = lower, ymax = upper, colour = question),
                width = 0.25, linewidth = 0.8) +
  geom_point(aes(colour = question), size = 3.5) +
  scale_colour_manual(values = q_colors, guide = "none") +
  scale_x_continuous(breaks = d_key$d_index, labels = d_key$d_label,
                     limits = c(0.5, n_d + 0.5), expand = c(0, 0)) +
  scale_y_continuous(breaks = c(0, 5, 10)) +
  coord_cartesian(ylim = y_range) +
  # Questions en LIGNES (empilees verticalement)
  facet_grid(question ~ ., labeller = labeller(question = q_labels)) +
  labs(
    x = "Asynchrony delay",
    y = paste0("Score (mean \u00b1 ", toupper(err_type), ")")
  ) +
  theme_minimal(base_size = 14) +
  theme(
    panel.grid      = element_blank(),
    axis.line       = element_line(colour = "black", linewidth = 0.2),
    axis.ticks      = element_line(colour = "black", linewidth = 0.2),
    axis.text       = element_text(colour = "black", size = 15),
    strip.text.y    = element_text(face = "bold", size = 17, angle = 0, hjust = 0),
    panel.spacing.y = unit(0.8, "lines"),
    axis.title      = element_text(size = 17)
  )
print(inv_forest_Q)

save_fig(inv_forest_Q, "inv_forest_plot_questions_FBI",
         width = 10, height = 1.5 * n_q + 1)
