# =============================================================================
# 04_questionnaires.R : effet de l'asynchronie sur Q1 a Q4
# =============================================================================
source(here::here("analysis", "functions", "01_import_nettoyage.R"), local = TRUE,
       encoding = "UTF-8")

# ---- Descriptifs ------------------------------------------------------------
descriptives_Q <- purrr::map(purrr::set_names(Q_cols), ~ describe_by_sync(FBI_pilote_Q, .x))
print(descriptives_Q)

# ---- Analyses (meme procedure pour Q1 a Q4) ---------------------------------
res_Q <- purrr::map(purrr::set_names(Q_cols), ~ run_rm_analysis(FBI_pilote_Q, .x))

for (q in Q_cols) {
  print_rm(res_Q[[q]])
  export_rm_results(res_Q[[q]], q)
}

# ---- Figures ------------------------------------------------------------------
for (i in seq_along(Q_cols)) {
  q <- Q_cols[i]

  p_global <- plot_group_line(
    FBI_pilote_Q, q, ylab = paste("Question", i), xlab = "Asynchrony delay (ms)",
    color = "blue4", ylim = c(0, 10), point_size = 1.5
  )
  print(p_global)
  save_fig(p_global, paste0("global_", q))

  p_indiv <- plot_indiv_facets(FBI_pilote_Q, q, ylab = q, err = "sd")
  print(p_indiv)
  save_fig(p_indiv, paste0("indiv_", q), width = 12, height = 8)
}
