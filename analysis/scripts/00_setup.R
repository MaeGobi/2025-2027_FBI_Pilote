# =============================================================================
# 00_setup.R : configuration commune a tous les scripts
# -----------------------------------------------------------------------------
# - Les scripts 02 a 08 commencent par charger ce fichier (via 01_import...).
# - Le jeu de participants analyse est choisi par la variable `current_set`,
#   definie par run_all.R ("all" ou "excl_P1_P4"). Si un script est lance seul,
#   le jeu par defaut est "all".
# - Sauvegarder les scripts en UTF-8 (RStudio : File > Save with Encoding).
# =============================================================================

# ---- 1. Paquets -------------------------------------------------------------
required_pkgs <- c(
  "here", "dplyr", "tidyr", "purrr", "ggplot2", "ggpubr", "patchwork", "scales",
  "rstatix", "psych", "flextable", "officer", "boot",
  "lme4", "lmerTest", "pbkrtest", "emmeans", "performance", "parameters",
  "see", "qqplotr"
)
# Distingue "non installe" de "installe mais ne se charge pas" (et donne le message d'erreur)
check_pkg <- function(p) {
  if (!nzchar(system.file(package = p))) {
    return("non installe dans la bibliotheque R active")
  }
  tryCatch({ loadNamespace(p); NA_character_ },
           error = function(e) paste("installe mais ne se charge pas :", conditionMessage(e)))
}
pkg_status <- vapply(required_pkgs, check_pkg, character(1))
pkg_problems <- pkg_status[!is.na(pkg_status)]
if (length(pkg_problems) > 0) {
  stop("Paquets en probleme :\n",
       paste0("  - ", names(pkg_problems), " : ", pkg_problems, collapse = "\n"),
       "\nBibliotheques R actives : ", paste(.libPaths(), collapse = " ; "),
       "\nSi un paquet est non installe : uvr add <paquet>, puis Session > Restart R.",
       call. = FALSE)
}

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(purrr)
  library(ggplot2)
  library(ggpubr)
  library(patchwork)
  library(scales)
  library(rstatix)
  library(lmerTest)   # masque lme4::lmer (voulu : p-values Kenward-Roger)
  library(emmeans)
  library(parameters)
  library(performance)
})
# psych n'est PAS attache (il masque des fonctions de ggplot2) : psych::describe()

# ---- 2. Reproductibilite ----------------------------------------------------
SEED <- 2026L
set.seed(SEED)

# Iterations bootstrap des LMM (mettre 0 pour sauter le bootstrap lors d'un test)
LMM_BOOT_ITER <- 1000

# ---- 3. Donnees -------------------------------------------------------------
DATA_FILE   <- "26_11_data_pilot_delay.csv"
QUEST_FILE  <- "26_12_pilot_questionnaires.csv"
SYNC_LEVELS <- c("0", "150", "300", "450", "600", "750", "1000")
# Les essais "courts" (perception de la synchronie) portent le suffixe _short
SYNC_LEVELS_SHORT <- paste0(SYNC_LEVELS, "_short")
# Perception de la synchronie : 1 essai par delai jusqu'a P14, 3 essais a partir de P15
PERC_3TRIALS_FROM <- 15

# ---- 4. Jeux de participants ------------------------------------------------
ANALYSIS_SETS <- list(
  all        = paste0("P", 1:18),   # tous les participants
  excl_P1_P4 = paste0("P", 5:18)    # P1 a P4 exclus
)
SET_LABELS <- c(all = "P1-18", excl_P1_P4 = "P5-18")

current_set <- get0("current_set", envir = globalenv(), ifnotfound = "all")
stopifnot(current_set %in% names(ANALYSIS_SETS))
participants_included <- ANALYSIS_SETS[[current_set]]
set_label <- SET_LABELS[[current_set]]

# ---- 5. Dossiers de sortie (un sous-dossier par jeu de participants) --------
dir_fig     <- here::here("analysis", "figures", current_set)
dir_tab     <- here::here("analysis", "tables",  current_set)
dir_res     <- here::here("analysis", "results", current_set)
dir_lmm_fig <- file.path(dir_fig, "LMM")
dir_lmm_tab <- file.path(dir_tab, "LMM")
for (d in c(dir_fig, dir_tab, dir_res, dir_lmm_fig, dir_lmm_tab)) {
  dir.create(d, recursive = TRUE, showWarnings = FALSE)
}

# ---- 6. Fonctions -----------------------------------------------------------
source(here::here("analysis", "functions", "functions.R"), local = TRUE,
       encoding = "UTF-8")

message("Jeu d'analyse : ", current_set, " (", set_label, ", ",
        length(participants_included), " participants vises)")

