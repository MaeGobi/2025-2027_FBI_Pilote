# =============================================================================
# 05_LMM_selfloc.R : modeles lineaires mixtes sur l'auto-localisation
# =============================================================================
source(here::here("analysis", "functions", "01_import_nettoyage.R"), local = TRUE,
       encoding = "UTF-8")

rhs_selfloc <- list(
  m0 = "synchrony",                                       # synchronie
  m1 = "synchrony + ball_velocity",                       # + vitesse de la balle
  m2 = "synchrony + ball_velocity + Age_centered",        # + age
  m3 = "synchrony + ball_velocity + CDS"                  # + CDS
)

# m2 et m3 ne sont pas emboites : on les compare par AIC/BIC, pas par test du
# rapport de vraisemblance. Les suites emboitees sont m0>m1>m2 et m1>m3.
fit_selfloc <- fit_lmm_set(
  data     = FBI_pilote_full,
  response = "selfloc",
  rhs      = rhs_selfloc,
  label    = "selfloc",
  chains   = list(age = c("m0", "m1", "m2"), cds = c("m1", "m3"))
)

print_lmm_fit(fit_selfloc)
export_lmm_tables(fit_selfloc)
