# =============================================================================
# functions.R : fonctions reutilisees (charge par 00_setup.R)
# =============================================================================

# ---- Donnees ----------------------------------------------------------------

# Convertit facteur / texte a virgule decimale en numerique
to_numeric <- function(x) {
  if (is.numeric(x)) return(x)
  as.numeric(gsub(",", ".", as.character(x), fixed = TRUE))
}

as_sync_factor <- function(x) factor(as.character(x), levels = SYNC_LEVELS)

as_participant_factor <- function(x) {
  droplevels(factor(as.character(x), levels = participants_included))
}

# Statistiques descriptives par delai de synchronie
describe_by_sync <- function(data, var) {
  data %>%
    dplyr::group_by(synchrony) %>%
    dplyr::summarise(
      N      = dplyr::n(),
      Valid  = sum(!is.na(.data[[var]])),
      Na     = sum(is.na(.data[[var]])),
      mean   = mean(.data[[var]], na.rm = TRUE),
      median = stats::median(.data[[var]], na.rm = TRUE),
      sd     = stats::sd(.data[[var]], na.rm = TRUE),
      min    = min(.data[[var]], na.rm = TRUE),
      max    = max(.data[[var]], na.rm = TRUE),
      .groups = "drop"
    )
}

# Moyenne par participant x synchronie, participants complets uniquement.
# Renvoie les colonnes participants, synchrony, value.
aggregate_rm <- function(data, var) {
  data %>%
    dplyr::filter(!is.na(.data[[var]])) %>%
    droplevels() %>%
    dplyr::group_by(participants, synchrony) %>%
    dplyr::summarise(value = mean(.data[[var]], na.rm = TRUE), .groups = "drop") %>%
    dplyr::group_by(participants) %>%
    dplyr::filter(dplyr::n_distinct(synchrony) == nlevels(synchrony)) %>%
    dplyr::ungroup() %>%
    droplevels()
}

# ---- Sauvegardes ------------------------------------------------------------

# suffix : par defaut l'etiquette du jeu de participants (ex. "P1-18") ;
# NULL pour ne pas en ajouter (figures dont le nom porte deja les participants).
save_fig <- function(plot, name, width = 10, height = 8, dir = dir_fig, dpi = 300,
                     suffix = set_label) {
  file <- paste0(name, if (!is.null(suffix)) paste0("_", suffix), ".png")
  ggplot2::ggsave(filename = file, path = dir, plot = plot,
                  width = width, height = height, dpi = dpi)
  invisible(file.path(dir, file))
}

save_docx <- function(df, name, dir = dir_tab) {
  ft  <- flextable::autofit(flextable::flextable(df))
  doc <- flextable::body_add_flextable(officer::read_docx(), ft)
  print(doc, target = file.path(dir, paste0(name, "_", set_label, ".docx")))
}

# ---- Analyse a mesures repetees (ANOVA + t + Friedman + Wilcoxon) -------------
# Wilcoxon : un seul appel avec correction de Bonferroni renvoie a la fois
# la p-value brute (p) et la p-value corrigee (p.adj) : les deux sont gardees.
run_rm_analysis <- function(data, var, seed = SEED) {
  d <- aggregate_rm(data, var)
  n_part <- dplyr::n_distinct(d$participants)
  message(var, " : ", n_part, " participants avec donnees completes sur ",
          dplyr::n_distinct(data$participants), " dans le jeu")

  shapiro_all     <- stats::shapiro.test(d$value)
  shapiro_by_sync <- d %>% dplyr::group_by(synchrony) %>% rstatix::shapiro_test(value)

  anova_obj   <- rstatix::anova_test(data = d, dv = value, wid = participants,
                                     within = synchrony)
  anova_table <- rstatix::get_anova_table(anova_obj, correction = "auto")

  t_tests <- rstatix::pairwise_t_test(d, value ~ synchrony, paired = TRUE,
                                      p.adjust.method = "bonferroni") %>%
    dplyr::mutate(.y. = var)
  cohens  <- rstatix::cohens_d(d, value ~ synchrony, paired = TRUE) %>%
    dplyr::mutate(.y. = var)

  friedman <- stats::friedman.test(value ~ synchrony | participants, data = d)
  set.seed(seed)   # intervalle bootstrap reproductible
  friedman_es <- rstatix::friedman_effsize(d, value ~ synchrony | participants,
                                           ci = TRUE, conf.level = 0.95,
                                           ci.type = "perc", nboot = 1000)

  wilcoxon <- rstatix::wilcox_test(d, value ~ synchrony, paired = TRUE,
                                   p.adjust.method = "bonferroni") %>%
    dplyr::transmute(
      Variable = var, group1, group2, n1, n2, statistic,
      p_uncorrected     = p,
      p_bonferroni      = p.adj,
      signif_bonferroni = p.adj.signif
    )

  list(var = var, data = d, n_participants = n_part,
       shapiro_all = shapiro_all, shapiro_by_sync = shapiro_by_sync,
       anova_obj = anova_obj, anova_table = anova_table,
       t_tests = t_tests, cohens_d = cohens,
       friedman = friedman, friedman_effsize = friedman_es,
       wilcoxon = wilcoxon)
}

print_rm <- function(res) {
  cat("\n=====", res$var, ":", res$n_participants, "participants complets =====\n")
  cat("\nNormalite (Shapiro, valeurs agregees)\n");       print(res$shapiro_all)
  cat("\nNormalite par delai\n");                         print(res$shapiro_by_sync, n = Inf)
  cat("\nANOVA, Mauchly, corrections GG/HF\n");           print(res$anova_obj)
  cat("\nTable ANOVA (correction automatique)\n");        print(res$anova_table)
  cat("\nPost hoc : t apparies (Bonferroni)\n");          print(res$t_tests, n = Inf)
  cat("\nd de Cohen apparie\n");                          print(res$cohens_d, n = Inf)
  cat("\nFriedman\n");                                    print(res$friedman)
  print(res$friedman_effsize)
  cat("\nWilcoxon apparies : p brute (p_uncorrected) et Bonferroni (p_bonferroni)\n")
  print(res$wilcoxon, n = Inf)
  invisible(res)
}

export_rm_results <- function(res, name) {
  tag <- paste0(name, "_", set_label)
  saveRDS(res, file.path(dir_res, paste0("rm_", tag, ".rds")))
  tab <- res$wilcoxon %>% dplyr::mutate(dplyr::across(where(is.numeric), ~ round(.x, 3)))
  save_docx(tab, paste0("wilcoxon_", name))
  utils::write.csv2(res$wilcoxon, file.path(dir_tab, paste0("wilcoxon_", tag, ".csv")),
                    row.names = FALSE)
  utils::write.csv2(res$t_tests, file.path(dir_tab, paste0("t_tests_", tag, ".csv")),
                    row.names = FALSE)
  utils::write.csv2(as.data.frame(res$anova_table),
                    file.path(dir_tab, paste0("anova_", tag, ".csv")), row.names = FALSE)
  invisible(res)
}

# ---- Graphiques -------------------------------------------------------------

# Courbe de groupe : moyenne +/- ecart type par delai.
# `color` : une couleur, ou le nom d'une colonne (ex. "ball_velocity") pour grouper.
plot_group_line <- function(data, var, ylab, xlab = "Asynchrony delay (ms)",
                            color = "turquoise4", ylim = NULL, point_size = 3,
                            text_size = c(18, 22), legend_inside = FALSE) {
  p <- ggpubr::ggline(data, x = "synchrony", y = var, color = color,
                      linewidth = 1, point.size = point_size, add = "mean_sd") +
    labs(y = ylab, x = xlab) +
    theme(axis.text = element_text(size = text_size[1]),
          axis.title = element_text(size = text_size[2]))
  if (!is.null(ylim)) p <- p + coord_cartesian(ylim = ylim)
  if (legend_inside) {
    legend_pos <- if (utils::packageVersion("ggplot2") >= "3.5.0") {
      theme(legend.position = "inside", legend.position.inside = c(0.98, 0.98))
    } else {
      theme(legend.position = c(0.98, 0.98))
    }
    p <- p + legend_pos + theme(
      legend.justification = c("right", "top"),
      legend.background = element_rect(fill = "white", colour = "grey80"),
      legend.title = element_text(size = 16), legend.text = element_text(size = 14)
    ) + guides(color = guide_legend(ncol = 1))
  }
  p
}

# Un panneau par participant ; `group` = colonne qui definit les lignes/couleurs.
# err : "sd" (ecart type) ou "se" (erreur standard) ; l'etiquette suit le choix.
plot_indiv_facets <- function(data, var, group = "participants", ylab = var,
                              xlab = "Asynchrony delay (ms)", err = c("sd", "se"),
                              legend_title = NULL) {
  err <- match.arg(err)
  err_fun <- if (err == "sd") ggpubr::mean_sd else ggplot2::mean_se
  p <- ggplot(data, aes(x = synchrony, y = .data[[var]],
                        group = .data[[group]], colour = .data[[group]])) +
    stat_summary(fun = mean, geom = "point") +
    stat_summary(fun.data = err_fun, geom = "errorbar", width = 0.3) +
    stat_summary(fun = mean, geom = "line") +
    facet_wrap(~ participants) +
    labs(x = xlab, y = paste0(ylab, " (mean \u00b1 ", toupper(err), ")"),
         colour = legend_title) +
    theme_minimal()
  if (group == "participants") p <- p + theme(legend.position = "none")
  p
}

# ---- LMM --------------------------------------------------------------------
# rhs    : liste nommee de parties droites, ex. list(m0 = "synchrony", ...)
# chains : liste de suites de modeles EMBOITES a comparer par test du rapport de
#          vraisemblance, ex. list(age = c("m0", "m1", "m2")).
# Tous les modeles sont ajustes sur les memes lignes (cas complets).
lrt_chain <- function(ic, chain) {
  x <- ic[match(chain, ic$model), c("model", "npar", "logLik", "AIC", "BIC")]
  x$Chisq <- c(NA, 2 * diff(x$logLik))
  x$Df    <- c(NA, diff(x$npar))
  x$p     <- ifelse(is.na(x$Chisq), NA,
                    stats::pchisq(x$Chisq, x$Df, lower.tail = FALSE))
  x
}

fit_lmm_set <- function(data, response, rhs, label, chains = list(),
                        boot_iter = LMM_BOOT_ITER, diag_dir = dir_lmm_fig,
                        seed = SEED) {
  forms <- lapply(rhs, function(r) {
    stats::as.formula(paste(response, "~", r, "+ (1 | participants)"))
  })
  vars     <- unique(unlist(lapply(forms, all.vars)))
  complete <- stats::complete.cases(data[, vars, drop = FALSE])
  if (any(!complete)) {
    message(label, " : ", sum(!complete), " lignes ecartees (valeurs manquantes) ",
            "pour que tous les modeles portent sur les memes donnees")
  }
  d <- droplevels(data[complete, , drop = FALSE])

  # Appel autonome : les donnees sont rangees sous un nom unique dans l'environnement
  # global et la formule est ecrite dans l'appel. Des paquets reevaluent l'appel du
  # modele depuis un autre environnement (ex. lmerTest::as_lmerModLmerTest pendant le
  # bootstrap) ; avec `data = d` ils ne retrouvent pas `d` et echouent avec
  # "Unable to extract deviance function from model fit".
  data_name <- make.names(paste0(".lmm_data_", label, "_", current_set))
  assign(data_name, d, envir = globalenv())
  models <- lapply(forms, function(f) {
    eval(bquote(lmerTest::lmer(.(f), data = .(as.name(data_name)), REML = TRUE)))
  })

  # Comparaison : refit en ML (REML non comparable entre effets fixes differents)
  ml <- lapply(models, lme4::refitML)
  ic <- data.frame(
    model  = names(ml),
    n_obs  = vapply(ml, stats::nobs, numeric(1)),
    npar   = vapply(ml, function(m) attr(stats::logLik(m), "df"), numeric(1)),
    logLik = vapply(ml, function(m) as.numeric(stats::logLik(m)), numeric(1)),
    AIC    = vapply(ml, stats::AIC, numeric(1)),
    BIC    = vapply(ml, stats::BIC, numeric(1)),
    row.names = NULL
  )
  lrt <- lapply(chains, function(ch) lrt_chain(ic, ch))

  results <- lapply(names(models), function(nm) {
    x <- models[[nm]]

    fig <- tryCatch({
      ggplot2::ggsave(
        file.path(diag_dir, paste0("diagnostic_", label, "_", nm, "_LMM_", set_label, ".png")),
        plot = plot(performance::check_model(x)), width = 10, height = 12, dpi = 120)
      "ok"
    }, error = function(e) conditionMessage(e))

    emm_sync <- emmeans::emmeans(x, ~ synchrony, pbkrtest.limit = 10000,
                                 lmer.df = "kenward-roger")
    set.seed(seed)
    boot <- if (boot_iter > 0) {
      # bootstrap sur l'objet lme4 (meme modele, sans couche lmerTest)
      parameters::model_parameters(methods::as(x, "lmerMod"), bootstrap = TRUE,
                                   iterations = boot_iter)
    } else NULL

    list(
      figure       = fig,
      anova        = stats::anova(x, ddf = "Kenward-Roger"),
      summary      = summary(x, ddf = "Kenward-Roger"),
      parameters   = parameters::model_parameters(x),
      boot_param   = boot,
      collinearity = tryCatch(performance::check_collinearity(x), error = function(e) NA),
      singular     = lme4::isSingular(x),
      emm          = summary(emm_sync),
      posthoc_all  = pairs(emm_sync, adjust = "tukey"),   # toutes les paires
      posthoc_ctrl = emmeans::contrast(emm_sync, method = "trt.vs.ctrl",
                                       ref = 1, adjust = "dunnett")  # vs delai 0
    )
  })
  names(results) <- names(models)

  list(label = label, data = d, data_name = data_name, models = models,
       comparison = list(ic = ic, lrt = lrt), results = results)
}

print_lmm_fit <- function(fit) {
  cat("\n=====", fit$label, "=====\n")
  cat("\nComparaison des modeles (refit ML)\n"); print(fit$comparison$ic)
  for (nm in names(fit$comparison$lrt)) {
    cat("\nTest du rapport de vraisemblance, suite :", nm, "\n")
    print(fit$comparison$lrt[[nm]])
  }
  for (m in names(fit$results)) {
    r <- fit$results[[m]]
    cat("\n---- ", fit$label, " / ", m, " (singulier : ", r$singular,
        " ; figure : ", r$figure, ") ----\n", sep = "")
    print(r$parameters)
    print(r$anova)
  }
  invisible(fit)
}

export_lmm_tables <- function(fit, label = fit$label, dir = dir_lmm_tab) {
  tag <- paste0(label, "_", set_label)
  saveRDS(fit, file.path(dir_res, paste0("lmm_", tag, ".rds")))
  utils::write.csv2(fit$comparison$ic,
                    file.path(dir, paste0("lmm_", tag, "_comparison_AIC_BIC.csv")),
                    row.names = FALSE)
  for (nm in names(fit$comparison$lrt)) {
    utils::write.csv2(fit$comparison$lrt[[nm]],
                      file.path(dir, paste0("lmm_", tag, "_LRT_", nm, ".csv")),
                      row.names = FALSE)
  }
  for (m in names(fit$results)) {
    r <- fit$results[[m]]
    w <- function(obj, what, rn = FALSE) {
      utils::write.csv2(as.data.frame(obj),
                        file.path(dir, paste0("lmm_", tag, "_", m, "_", what, ".csv")),
                        row.names = rn)
    }
    w(r$parameters, "fixed_effects")
    w(r$anova, "anova_KR", rn = TRUE)
    w(r$emm, "emm")
    w(r$posthoc_all, "posthoc_tukey")
    w(r$posthoc_ctrl, "posthoc_dunnett")
    if (!is.null(r$boot_param)) w(r$boot_param, "fixed_effects_bootstrap")
  }
  invisible(fit)
}
