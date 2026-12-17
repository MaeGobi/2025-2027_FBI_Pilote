# =============================================================================
# 01_import_nettoyage.R : import, nettoyage, jointure des covariables
# -----------------------------------------------------------------------------
# Produit (dans l'environnement du script appelant) :
#   dataset          donnees brutes
#   FBI_pilote       essais avec auto-localisation (selfloc), sans covariables
#   FBI_pilote_full  FBI_pilote + toutes les colonnes du fichier questionnaires
#   FBI_pilote_Q     essais avec Q1 a Q4 + toutes les colonnes questionnaires
#   FBI_pilote_perc  essais "courts" (perception, 0/1) + colonnes questionnaires
# =============================================================================
source(here::here("analysis", "functions", "00_setup.R"), local = TRUE,
       encoding = "UTF-8")

# ---- Donnees brutes ----------------------------------------------------------
dataset <- read.csv2(
  file = here::here("data", "databases", DATA_FILE),
  header = TRUE, sep = ";", dec = ",", stringsAsFactors = TRUE,
  na.strings = c("NA", "")
)

# Excel change parfois la casse (V2/v2, V4/v4) : on uniformise en minuscules pour que
# R ne voie que 2 niveaux de vitesse de balle.
dataset$ball_velocity <- factor(tolower(as.character(dataset$ball_velocity)))
if (nlevels(dataset$ball_velocity) != 2) {
  warning("ball_velocity a ", nlevels(dataset$ball_velocity), " niveaux (2 attendus) : ",
          paste(levels(dataset$ball_velocity), collapse = ", "))
}

absents <- setdiff(participants_included, unique(as.character(dataset$participants)))
if (length(absents) > 0) {
  warning("Participants absents du fichier de donnees : ",
          paste(absents, collapse = ", "))
}

# ---- Auto-localisation (selfloc) -------------------------------------------
cols_selfloc <- c("ball_pos_x", "selfloc", "ball_pos_x.10", "head_pos_x", "head_pos_x.10")

FBI_pilote <- dataset %>%
  dplyr::filter(
    participants %in% participants_included,
    as.character(synchrony) %in% SYNC_LEVELS,
    !is.na(selfloc)
  ) %>%
  droplevels()

FBI_pilote[cols_selfloc] <- lapply(FBI_pilote[cols_selfloc], to_numeric)

# selfloc est recalculee a partir des positions (comme dans l'ancien script) ;
# on controle qu'elle est coherente avec la colonne du fichier.
selfloc_fichier    <- FBI_pilote$selfloc
FBI_pilote$selfloc <- FBI_pilote$ball_pos_x.10 - FBI_pilote$head_pos_x.10
ecart_max <- suppressWarnings(max(abs(selfloc_fichier - FBI_pilote$selfloc), na.rm = TRUE))
if (is.finite(ecart_max) && ecart_max > 1e-6) {
  warning("selfloc recalculee differe de la colonne du fichier (ecart max = ",
          signif(ecart_max, 3), "). A verifier.")
}
n_na <- sum(is.na(FBI_pilote$selfloc))
if (n_na > 0) {
  message(n_na, " essais ecartes : positions manquantes, selfloc non calculable")
  FBI_pilote <- dplyr::filter(FBI_pilote, !is.na(selfloc))
}

FBI_pilote$synchrony    <- as_sync_factor(FBI_pilote$synchrony)
FBI_pilote$participants <- as_participant_factor(FBI_pilote$participants)

# ---- Fichier questionnaires (toutes les colonnes) ------------------------------
questionnaires <- read.csv2(
  file = here::here("data", "databases", QUEST_FILE),
  stringsAsFactors = FALSE, na.strings = c("NA", "")
)
# Covariables utilisees dans les LMM (verifiees) ; TOUTES les autres colonnes du
# fichier questionnaires sont conservees et jointes aux donnees.
cols_model <- c("Age", "Age_centered", "CDS")
manquantes <- setdiff(c("participants", cols_model), names(questionnaires))
if (length(manquantes) > 0) {
  stop("Colonnes absentes du fichier questionnaires : ",
       paste(manquantes, collapse = ", "))
}

# Colonnes fantomes creees par Excel (X, X.1, ... entierement vides) : ecartees
fantomes <- grepl("^X(\\.[0-9]+)?$", names(questionnaires)) &
  vapply(questionnaires, function(x) all(is.na(x)), logical(1))
if (any(fantomes)) {
  message(sum(fantomes), " colonnes vides sans nom (X, X.1, ...) ecartees du fichier questionnaires")
}

quest_cov <- questionnaires[, !fantomes, drop = FALSE] %>%
  dplyr::filter(!is.na(participants), participants != "") %>%      # lignes vides
  dplyr::mutate(participants = as.character(participants),
                dplyr::across(dplyr::all_of(cols_model), to_numeric))
message("Questionnaires : ", ncol(quest_cov) - 1, " colonnes, ",
        nrow(quest_cov), " participants")

if (anyDuplicated(quest_cov$participants) > 0) {
  stop("Participants en double dans le fichier questionnaires : ",
       paste(unique(quest_cov$participants[duplicated(quest_cov$participants)]),
             collapse = ", "))
}

# Jointure qui conserve l'ordre des lignes (contrairement a merge())
join_covariates <- function(df) {
  out <- df %>%
    dplyr::mutate(participants = as.character(participants)) %>%
    dplyr::left_join(quest_cov, by = "participants", suffix = c("", ".quest")) %>%
    dplyr::mutate(participants = as_participant_factor(participants))
  stopifnot(nrow(out) == nrow(df))
  conflits <- intersect(setdiff(names(df), "participants"),
                        setdiff(names(quest_cov), "participants"))
  if (length(conflits) > 0) {
    message("Colonnes de meme nom dans les donnees et les questionnaires (suffixe .quest ",
            "pour celles des questionnaires) : ", paste(conflits, collapse = ", "))
  }
  incomplets <- unique(as.character(out$participants[!stats::complete.cases(
    out[, cols_model])]))
  if (length(incomplets) > 0) {
    warning("Covariables (Age, Age_centered, CDS) manquantes pour : ",
            paste(incomplets, collapse = ", "))
  }
  out
}

FBI_pilote_full <- join_covariates(FBI_pilote)

# ---- Questionnaires Q1 a Q4 -------------------------------------------------
Q_cols <- paste0("Q", 1:4)

FBI_pilote_Q <- dataset %>%
  dplyr::filter(
    participants %in% participants_included,
    as.character(synchrony) %in% SYNC_LEVELS,
    !is.na(Q1), !is.na(Q2), !is.na(Q3), !is.na(Q4)
  ) %>%
  droplevels()

FBI_pilote_Q[Q_cols]        <- lapply(FBI_pilote_Q[Q_cols], to_numeric)
FBI_pilote_Q$synchrony      <- as_sync_factor(FBI_pilote_Q$synchrony)
FBI_pilote_Q$participants   <- as_participant_factor(FBI_pilote_Q$participants)
FBI_pilote_Q                <- join_covariates(FBI_pilote_Q)

# ---- Perception de la synchronie ----------------------------------------------
# Essais "courts" (synchrony = "0_short", "150_short", ...), reetiquetes 0 a 1000.
FBI_pilote_perc <- dataset %>%
  dplyr::filter(
    participants %in% participants_included,
    as.character(synchrony) %in% SYNC_LEVELS_SHORT,
    !is.na(perceptionofsynchrony)
  ) %>%
  droplevels()
FBI_pilote_perc$synchrony <- factor(as.character(FBI_pilote_perc$synchrony),
                                    levels = SYNC_LEVELS_SHORT, labels = SYNC_LEVELS)
FBI_pilote_perc$participants <- as_participant_factor(FBI_pilote_perc$participants)
FBI_pilote_perc$perceptionofsynchrony <- to_numeric(FBI_pilote_perc$perceptionofsynchrony)
FBI_pilote_perc <- join_covariates(FBI_pilote_perc)

# ---- Resume + sauvegarde -----------------------------------------------------
message("selfloc : ", nrow(FBI_pilote), " essais, ",
        dplyr::n_distinct(FBI_pilote$participants), " participants")
message("Q1-Q4   : ", nrow(FBI_pilote_Q), " essais, ",
        dplyr::n_distinct(FBI_pilote_Q$participants), " participants")
message("Perception : ", nrow(FBI_pilote_perc), " essais, ",
        dplyr::n_distinct(FBI_pilote_perc$participants), " participants")

dir.create(here::here("data", "processed"), showWarnings = FALSE, recursive = TRUE)
saveRDS(list(FBI_pilote = FBI_pilote, FBI_pilote_full = FBI_pilote_full,
             FBI_pilote_Q = FBI_pilote_Q,
             FBI_pilote_perc = FBI_pilote_perc),
        here::here("data", "processed", paste0("donnees_preparees_", current_set, ".rds")))