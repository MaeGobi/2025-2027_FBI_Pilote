# =============================================================================
# run_all.R : lance toute l'analyse pour chaque jeu de participants
# -----------------------------------------------------------------------------
# Usage (projet ouvert dans RStudio, ou R lance a la racine du projet) :
#   source("analysis/scripts/run_all.R", encoding = "UTF-8")
# Les scripts 01 a 08 et les fonctions sont dans analysis/functions/.
# Chaque script tourne dans un environnement vierge : aucun objet ne passe de
# l'un a l'autre, ce qui garantit que l'ordre d'execution est bien suffisant.
# =============================================================================

sets_to_run <- c("all", "excl_P1_P4")

scripts <- c(
  "02_selfloc.R",
  "03_selfloc_z.R",
  "04_questionnaires.R",
  "05_LMM_selfloc.R",
  "06_LMM_questionnaires.R",
  "07_perception_synchronie.R",
  "08_forest_plots.R"
)

dir.create(here::here("analysis", "results"), showWarnings = FALSE, recursive = TRUE)

for (s in sets_to_run) {
  assign("current_set", s, envir = globalenv())
  log_file <- here::here("analysis", "results", paste0("console_", s, ".txt"))
  sink(log_file, split = TRUE)
  tryCatch({
    for (f in scripts) {
      cat("\n\n########## ", f, " [", s, "] ##########\n", sep = "")
      source(here::here("analysis", "functions", f), local = new.env(),
             encoding = "UTF-8")
    }
  }, finally = sink())
}
rm("current_set", envir = globalenv())

# Trace de l'environnement logiciel
writeLines(utils::capture.output(utils::sessionInfo()),
           here::here("analysis", "results", "sessionInfo.txt"))
message("Termine. Sorties dans analysis/figures, analysis/tables, analysis/results.")
