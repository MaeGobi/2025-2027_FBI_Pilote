# =============================================================================
# 06_LMM_questionnaires.R : modeles lineaires mixtes sur Q1 a Q4
# =============================================================================
source(here::here("analysis", "functions", "01_import_nettoyage.R"), local = TRUE,
       encoding = "UTF-8")

rhs_Q <- list(
  m0 = "synchrony",                                  # synchronie
  m1 = "synchrony + Age_centered",                   # + age
  m2 = "synchrony + Age_centered + CDS"              # + CDS
)

# Les trois modeles sont emboites : une seule suite m0 > m1 > m2
fits_Q <- purrr::map(
  purrr::set_names(Q_cols),
  ~ fit_lmm_set(data = FBI_pilote_Q, response = .x, rhs = rhs_Q, label = .x,
                chains = list(emboites = c("m0", "m1", "m2")))
)

for (q in Q_cols) {
  print_lmm_fit(fits_Q[[q]])
  export_lmm_tables(fits_Q[[q]])
}
