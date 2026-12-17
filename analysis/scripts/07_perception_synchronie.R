# =============================================================================
# 07_perception_synchronie.R : perception de la synchronie
# -----------------------------------------------------------------------------
# - Jusqu'a P14 : 1 essai par delai (reponse Oui/Non) -> graphique en facettes.
# - A partir de P15 (PERC_3TRIALS_FROM dans 00_setup.R) : 3 essais par delai ->
#     * un graphique par participant (proportion de reponses "synchrone" +/- SD)
#     * un graphique au niveau du groupe (participants a partir de P15)
# Code des graphiques repris de l'ancien script ; seuls les participants
# concernes sont maintenant determines automatiquement.
# =============================================================================
source(here::here("analysis", "functions", "01_import_nettoyage.R"), local = TRUE,
       encoding = "UTF-8")

num_id      <- function(x) as.integer(sub("^P", "", as.character(x)))
range_label <- function(ids) paste0("P", min(num_id(ids)), "-", max(num_id(ids)))

ids_all    <- levels(FBI_pilote_perc$participants)
ids_1trial <- ids_all[num_id(ids_all) <  PERC_3TRIALS_FROM]   # 1 essai par delai
ids_3trial <- ids_all[num_id(ids_all) >= PERC_3TRIALS_FROM]   # 3 essais par delai

# ---- Controle du nombre d'essais par delai ------------------------------------
n_essais <- dplyr::count(FBI_pilote_perc, participants, synchrony)
verifier <- function(ids, attendu) {
  if (length(ids) == 0) return(invisible())
  d <- dplyr::filter(n_essais, participants %in% ids)
  incomplets <- d %>% dplyr::filter(n != attendu) %>% dplyr::pull(participants) %>%
    as.character() %>% unique()
  manquants <- ids[vapply(ids, function(i) sum(d$participants == i) < length(SYNC_LEVELS),
                          logical(1))]
  anormaux <- union(incomplets, manquants)
  if (length(anormaux) > 0) {
    warning("Perception : nombre d'essais different de ", attendu,
            " par delai (ou delais manquants) pour : ", paste(anormaux, collapse = ", "))
  }
}
verifier(ids_1trial, 1)
verifier(ids_3trial, 3)

# ---- Tableaux : proportion de reponses "synchrone" -----------------------------
perc_table <- FBI_pilote_perc %>%
  dplyr::group_by(participants, synchrony) %>%
  dplyr::summarise(n_essais = dplyr::n(),
                   n_synchrone = sum(perceptionofsynchrony),
                   proportion = mean(perceptionofsynchrony), .groups = "drop")
print(perc_table, n = Inf)
utils::write.csv2(perc_table,
                  file.path(dir_tab, paste0("perception_par_participant_", set_label, ".csv")),
                  row.names = FALSE)

if (length(ids_3trial) > 0) {
  perc_group <- perc_table %>%
    dplyr::filter(participants %in% ids_3trial) %>%
    dplyr::group_by(synchrony) %>%
    dplyr::summarise(n_participants = dplyr::n(),
                     proportion_moyenne = mean(proportion),
                     sd_entre_participants = stats::sd(proportion), .groups = "drop")
  print(perc_group)
  utils::write.csv2(perc_group,
                    file.path(dir_tab, paste0("perception_groupe_", range_label(ids_3trial),
                                              "_", set_label, ".csv")),
                    row.names = FALSE)
}
# ---- Niveau groupe : participants avec 1 essai par delai (avant P15) ------------------------
if (length(ids_1trial) > 0) {
  FBI_pilote_perc_1 <- droplevels(dplyr::filter(FBI_pilote_perc, participants %in% ids_1trial))
  
  global_perc_sync <- ggplot(FBI_pilote_perc_1, aes(synchrony, perceptionofsynchrony)) +
    stat_summary(fun = mean, geom = "bar", fill = "orchid4") +
    stat_summary(fun.data = ggpubr::mean_sd, geom = "errorbar", width = 0.2, color = "black") +
    labs(y = "Proportion of 'synchronous' response", x = "Asynchrony delay") +
    theme_minimal() +
    theme(axis.text = element_text(size = 14),
          axis.title = element_text(size = 20))
  print(global_perc_sync)
  save_fig(global_perc_sync, paste0("global_async_perc_", range_label(ids_1trial)),
           width = 12, height = 8, suffix = NULL)
} else {
  message("Aucun participant a partir de P", PERC_1TRIALS_FROM, " dans ce jeu : pas de graphique de groupe.")
}

# ---- Niveau individuel : participants avec 1 essai par delai (avant P15) -------------------
if (length(ids_1trial) > 0) {
  FBI_pilote_perc_1 <- droplevels(dplyr::filter(FBI_pilote_perc, participants %in% ids_1trial))
  
  indiv_perc_sync <- ggplot(FBI_pilote_perc_1,
                            aes(x = synchrony, y = perceptionofsynchrony, fill = participants)) +
    geom_col() +
    scale_fill_hue() +
    scale_y_continuous(limits = c(0, 1), breaks = c(0, 1), labels = c("No", "Yes")) +
    labs(y = "Synchronous response", x = "Asynchrony delay") +
    facet_wrap(~ participants) +
    theme_minimal() +
    theme(legend.position = "none",
          axis.text = element_text(size = 10),
          axis.title = element_text(size = 16))
  print(indiv_perc_sync)
  save_fig(indiv_perc_sync, paste0("indiv_async_perc_", range_label(ids_1trial)),
           width = 12, height = 8, suffix = NULL)
}

# ---- Niveau groupe : participants a partir de P15 (3 essais) ------------------------
if (length(ids_3trial) > 0) {
  FBI_pilote_perc_3 <- droplevels(dplyr::filter(FBI_pilote_perc, participants %in% ids_3trial))

  global_perc_sync <- ggplot(FBI_pilote_perc_3, aes(synchrony, perceptionofsynchrony, group = 1)) +
    stat_summary(fun = mean, geom = "line", color = "orchid4", linewidth = 1) +
    stat_summary(fun = mean, geom = "point", color = "orchid4", size = 8) +
    stat_summary(fun.data = ggpubr::mean_sd, geom = "errorbar", width = 0.2, color = "orchid4") +
    labs(y = "Proportion of 'synchronous' response", x = "Asynchrony delay") +
    theme_minimal() +
    theme(axis.text = element_text(size = 14),
          axis.title = element_text(size = 20))
  print(global_perc_sync)
  save_fig(global_perc_sync, paste0("global_async_perc_", range_label(ids_3trial)),
           width = 12, height = 8, suffix = NULL)
} else {
  message("Aucun participant a partir de P", PERC_3TRIALS_FROM, " dans ce jeu : pas de graphique de groupe.")
}


# ---- Niveau individuel : un graphique qui combine tous les participants à partir de P15 -------
if (length(ids_1trial) > 0) {
  FBI_pilote_perc_1 <- droplevels(dplyr::filter(FBI_pilote_perc, participants %in% ids_1trial))
  
  indiv_perc_sync <- ggplot(FBI_pilote_perc_1,
                            aes(x = synchrony, y = perceptionofsynchrony, fill = participants)) +
    geom_col() +
    scale_fill_hue() +
    scale_y_continuous(limits = c(0, 1), breaks = c(0, 1), labels = c("No", "Yes")) +
    labs(y = "Synchronous response", x = "Asynchrony delay") +
    facet_wrap(~ participants) +
    theme_minimal() +
    theme(legend.position = "none",
          axis.text = element_text(size = 10),
          axis.title = element_text(size = 16))
  print(indiv_perc_sync)
  save_fig(indiv_perc_sync, paste0("indiv_async_perc_", range_label(ids_1trial)),
           width = 12, height = 8, suffix = NULL)
}

plots_perc_3 <- list()
for (id in ids_3trial) {
  d_id <- droplevels(dplyr::filter(FBI_pilote_perc, participants == id))
  p <- ggplot(d_id, aes(synchrony, perceptionofsynchrony, group=1)) +
    stat_summary(fun = mean, geom = "line", color = "pink3", linewidth = 1) +
    stat_summary(fun = mean, geom = "point", color = "pink3", size = 5) +
    stat_summary(fun.data = ggpubr::mean_sd, geom = "errorbar", width = 0.2, color = "pink3") +
    labs(title = id, y = "Proportion of 'synchronous' response", x = "Asynchrony delay") +
    theme_minimal() +
    theme(axis.text = element_text(size = 14),
          axis.title = element_text(size = 20))
  print(p)
  save_fig(p, paste0("async_perc_", id), width = 12, height = 8, suffix = NULL)
  plots_perc_3[[id]] <- p
}


# ---- Niveau individuel : un graphique par participant (3 essais) ---------------------
plots_perc_3 <- list()
for (id in ids_3trial) {
  d_id <- droplevels(dplyr::filter(FBI_pilote_perc, participants == id))
  p <- ggplot(d_id, aes(synchrony, perceptionofsynchrony, group=1)) +
    stat_summary(fun = mean, geom = "line", color = "pink3", linewidth = 1) +
    stat_summary(fun = mean, geom = "point", color = "pink3", size = 5) +
    stat_summary(fun.data = ggpubr::mean_sd, geom = "errorbar", width = 0.2, color = "pink3") +
    labs(title = id, y = "Proportion of 'synchronous' response", x = "Asynchrony delay") +
    theme_minimal() +
    theme(axis.text = element_text(size = 14),
          axis.title = element_text(size = 20))
  print(p)
  save_fig(p, paste0("async_perc_", id), width = 12, height = 8, suffix = NULL)
  plots_perc_3[[id]] <- p
}

