
library(here)
library(rstatix)
library(effectsize)
library(boot)
library(tidyr)
library(dplyr)
library(rcompanion)
library(epitools)
library(flextable)
library(officer)
library(purrr)
library(broom)
library(readr)
library(multcomp)
library(ggpubr)
library(Rmisc)
library(ggplot2)
library(ggforce)
library(patchwork)
library(scales)

#############################################################################################################
# Data loading and preparation #
#############################################################################################################
here::here()
dataset <- read.csv2(file=here::here("FBI_Pilote", "databases", "26_11_data_pilot_delay.csv"), header = TRUE, sep = ";", dec = ",", stringsAsFactors = TRUE,  na.strings = c("NA", ""))

# Filter and reorganize dataset
FBI_pilote <- dataset %>%
  filter(
    participants %in% c("P1", "P2", "P3", "P4", "P5", "P6", "P7", "P8", "P9", "P10", "P11", 
                        "P12", "P13", "P14", "P15", "P16", "P17"),
    synchrony %in% c("0", "150", "300", "450", "600", "750", "1000"),
    !is.na(selfloc)
  ) %>%
  droplevels()

colonnes_num <- c("ball_pos_x", "selfloc", "ball_pos_x.10", "head_pos_x", "head_pos_x.10")

FBI_pilote[colonnes_num] <- lapply(FBI_pilote[colonnes_num], function(x) {
  x <- as.character(x)          # factor → character
  x <- gsub(",", ".", x)        # virgule décimale → point
  as.numeric(x)                 # character → numeric
})


questionnaires <- read.csv2(file = here::here("FBI_Pilote", "databases", "26_12_pilot_questionnaires.csv"))

FBI_pilote_full <- merge(FBI_pilote, questionnaires, by = "participants")
# ou : dplyr::left_join(FBI_pilote, questionnaires, by = "sub")

FBI_pilote_full$synchrony <- factor(FBI_pilote$synchrony, levels=c("0", "150", "300", "450", "600", 
                                                              "750", "1000"))




#############################################################################################################
# Linear Mixed Models on self location #
#############################################################################################################
library(lmerTest)
library(qqplotr)
library(parameters)
library(performance)
library(emmeans)

# Model 1 : synchrony
m0 <- lmer(selfloc ~ synchrony + (1 | participants), data = FBI_pilote_full, REML = TRUE)

# Model 2 : synchrony + balle velocity
m1 <- lmer(selfloc ~ synchrony + ball_velocity + (1 | participants), data = FBI_pilote_full, REML = TRUE)

# Model 3 : synchrony + balle velocity + age
m2 <- lmer(selfloc ~ synchrony + ball_velocity + Age_centered + (1 | participants), data = FBI_pilote_full, REML = TRUE)

# Model 4 : synchrony + balle velocity + CDS
m3 <- lmer(selfloc ~ synchrony + ball_velocity + CDS + (1 | participants), data = FBI_pilote_full, REML = TRUE)

# Note : anova(m0, m1, m2, m3) refait automatiquement les modèles en ML pour les comparer
anova(m0, m1, m2, m3)

models <- list(m0 = m0, m1 = m1, m2 = m2, m3 = m3)

dir.create(here::here("FBI_Pilote", "figures", "LMM"), showWarnings = FALSE)
res <- lapply(names(models), function(nm) {
  x <- models[[nm]]
  
  fig <- tryCatch({
    ggplot2::ggsave(here::here("FBI_Pilote", "figures", "LMM", paste0("diagnostic_", nm, "_LMM_FBI.png")),
                    plot = plot(check_model(x)),
                    width = 10, height = 12, dpi = 120)
    "ok"
  }, error = function(e) conditionMessage(e))
  
  # <-- 2. Calcul des moyennes marginales estimées (EMMs) avec Kenward-Roger
  emm_sync <- emmeans(x, ~ synchrony, pbkrtest.limit = 10000, lmer.df = "kenward-roger")
  
  list(figure       = fig,
       anova        = anova(x, ddf = "Kenward-Roger"),
       summary      = summary(x, ddf = "Kenward-Roger"),
       parameters   = model_parameters(x),
       boot_param   = model_parameters(x, bootstrap = TRUE, iterations = 1000),
       collinearity = tryCatch(check_collinearity(x), error = function(e) NA),
       singular     = isSingular(x),
       # <-- 3. Ajout des résultats emmeans à la liste
       emm          = summary(emm_sync),
       posthoc_all  = pairs(emm_sync, adjust = "tukey"), # Toutes les comparaisons 2 à 2 (21 paires)
       posthoc_ctrl = contrast(emm_sync, method = "trt.vs.ctrl", ref = 1, adjust = "dunnett")) # Vs condition "0" uniquement (6 paires)
})
names(res) <- names(models)

sapply(res, `[[`, "figure")   # "ok" pour chaque figure réussie
print(res)



#############################################################################################################
# Questionnaires analysis #
#############################################################################################################
# Filter and reorganize dataset #
#############################################################################################################
FBI_pilote_Q <- FBI_pilote_full %>%
  filter(
    participants %in% c("P1", "P2", "P3", "P4", "P5", "P6", "P7", "P8", "P9", 
                        "P10", "P11", "P12", "P13", "P14", "P15", "P16", "P17"),
    synchrony %in% c("0", "150", "300", "450", "600", "750", "1000"),
    !is.na(Q1) & !is.na(Q2) & !is.na(Q3) & !is.na(Q4)
  ) %>%
  droplevels()  

FBI_pilote_Q$synchrony <- factor(FBI_pilote_Q$synchrony, levels=c("0", "150", "300", "450", 
                                                                  "600", "750", "1000"))
FBI_pilote_Q$participants <- factor(FBI_pilote_Q$participants, levels=c("P1", "P2", "P3", "P4", 
                                                                        "P5", "P6", "P7", "P8", 
                                                                        "P9", "P10", "P11", "P12", 
                                                                        "P13", "P14", "P15", "P16"))

colonnes_num <- c("Q1", "Q2", "Q3", "Q4")

FBI_pilote_Q[colonnes_num] <- lapply(FBI_pilote_Q[colonnes_num], function(x) {
  x <- as.character(x)          # factor → character
  x <- gsub(",", ".", x)        # virgule décimale → point
  as.numeric(x)                 # character → numeric
})


sync <- FBI_pilote_Q$synchrony
Q1 <- FBI_pilote_Q$Q1
Q2 <- FBI_pilote_Q$Q2
Q3 <- FBI_pilote_Q$Q3
Q4 <- FBI_pilote_Q$Q4


#############################################################################################################
# LMM on Q1 #
#############################################################################################################
library(lmerTest)
library(qqplotr)
library(parameters)
library(performance)
library(emmeans)

# Model 1 : synchrony
m0_Q1 <- lmer(Q1 ~ synchrony + (1 | participants), data = FBI_pilote_Q, REML = TRUE)

# Model 2 : synchrony + Age
m1_Q1 <- lmer(Q1 ~ synchrony + Age_centered + (1 | participants), data = FBI_pilote_Q, REML = TRUE)

# Model 3 : synchrony + Age + CDS
m2_Q1 <- lmer(Q1 ~ synchrony + Age_centered + CDS + (1 | participants), data = FBI_pilote_Q, REML = TRUE)

# Note : anova(m0, m1, m2, m3) refait automatiquement les modèles en ML pour les comparer
anova(m0_Q1, m1_Q1, m2_Q1)

models_Q1 <- list(m0_Q1 = m0_Q1, m1_Q1 = m1_Q1, m2_Q1 = m2_Q1)

dir.create(here::here("FBI_Pilote", "figures", "LMM"), showWarnings = FALSE)
res_Q1 <- lapply(names(models_Q1), function(nm) {
  x <- models_Q1[[nm]]
  
  fig <- tryCatch({
    ggplot2::ggsave(here::here("FBI_Pilote", "figures", "LMM", paste0("diagnostic_", nm, "_LMM_FBI_Q1.png")),
                    plot = plot(check_model(x)),
                    width = 10, height = 12, dpi = 120)
    "ok"
  }, error = function(e) conditionMessage(e))
  
  # <-- 2. Calcul des moyennes marginales estimées (EMMs) avec Kenward-Roger
  emm_sync <- emmeans(x, ~ synchrony, pbkrtest.limit = 10000, lmer.df = "kenward-roger")
  
  list(figure       = fig,
       anova        = anova(x, ddf = "Kenward-Roger"),
       summary      = summary(x, ddf = "Kenward-Roger"),
       parameters   = model_parameters(x),
       boot_param   = model_parameters(x, bootstrap = TRUE, iterations = 1000),
       collinearity = tryCatch(check_collinearity(x), error = function(e) NA),
       singular     = isSingular(x),
       # <-- 3. Ajout des résultats emmeans à la liste
       emm          = summary(emm_sync),
       posthoc_all  = pairs(emm_sync, adjust = "tukey"), # Toutes les comparaisons 2 à 2 (21 paires)
       posthoc_ctrl = contrast(emm_sync, method = "trt.vs.ctrl", ref = 1, adjust = "dunnett")) # Vs condition "0" uniquement (6 paires)
})
names(res_Q1) <- names(models_Q1)

sapply(res_Q1, `[[`, "figure")   # "ok" pour chaque figure réussie
print(res_Q1)


#############################################################################################################
# LMM on Q2 #
#############################################################################################################
library(lmerTest)
library(qqplotr)
library(parameters)
library(performance)
library(emmeans)

# Model 1 : synchrony
m0_Q2 <- lmer(Q2 ~ synchrony + (1 | participants), data = FBI_pilote_Q, REML = TRUE)

# Model 2 : synchrony + Age
m1_Q2 <- lmer(Q2 ~ synchrony + Age_centered + (1 | participants), data = FBI_pilote_Q, REML = TRUE)

# Model 3 : synchrony + Age + CDS
m2_Q2 <- lmer(Q2 ~ synchrony + Age_centered + CDS + (1 | participants), data = FBI_pilote_Q, REML = TRUE)

# Note : anova(m0, m1, m2, m3) refait automatiquement les modèles en ML pour les comparer
anova(m0_Q2, m1_Q2, m2_Q2)

models_Q2 <- list(m0_Q2 = m0_Q2, m1_Q2 = m1_Q2, m2_Q2 = m2_Q2)

dir.create(here::here("FBI_Pilote", "figures", "LMM"), showWarnings = FALSE)
res_Q2 <- lapply(names(models_Q2), function(nm) {
  x <- models_Q2[[nm]]
  
  fig <- tryCatch({
    ggplot2::ggsave(here::here("FBI_Pilote", "figures", "LMM", paste0("diagnostic_", nm, "_LMM_FBI_Q1.png")),
                    plot = plot(check_model(x)),
                    width = 10, height = 12, dpi = 120)
    "ok"
  }, error = function(e) conditionMessage(e))
  
  # <-- 2. Calcul des moyennes marginales estimées (EMMs) avec Kenward-Roger
  emm_sync <- emmeans(x, ~ synchrony, pbkrtest.limit = 10000, lmer.df = "kenward-roger")
  
  list(figure       = fig,
       anova        = anova(x, ddf = "Kenward-Roger"),
       summary      = summary(x, ddf = "Kenward-Roger"),
       parameters   = model_parameters(x),
       boot_param   = model_parameters(x, bootstrap = TRUE, iterations = 1000),
       collinearity = tryCatch(check_collinearity(x), error = function(e) NA),
       singular     = isSingular(x),
       # <-- 3. Ajout des résultats emmeans à la liste
       emm          = summary(emm_sync),
       posthoc_all  = pairs(emm_sync, adjust = "tukey"), # Toutes les comparaisons 2 à 2 (21 paires)
       posthoc_ctrl = contrast(emm_sync, method = "trt.vs.ctrl", ref = 1, adjust = "dunnett")) # Vs condition "0" uniquement (6 paires)
})
names(res_Q2) <- names(models_Q2)

sapply(res_Q2, `[[`, "figure")   # "ok" pour chaque figure réussie
print(res_Q2)


#############################################################################################################
# LMM on Q3 #
#############################################################################################################
library(lmerTest)
library(qqplotr)
library(parameters)
library(performance)
library(emmeans)

# Model 1 : synchrony
m0_Q3 <- lmer(Q3~ synchrony + (1 | participants), data = FBI_pilote_Q, REML = TRUE)

# Model 2 : synchrony + Age
m1_Q3 <- lmer(Q3 ~ synchrony + Age_centered + (1 | participants), data = FBI_pilote_Q, REML = TRUE)

# Model 3 : synchrony + Age + CDS
m2_Q3 <- lmer(Q3 ~ synchrony + Age_centered + CDS + (1 | participants), data = FBI_pilote_Q, REML = TRUE)

# Note : anova(m0, m1, m2, m3) refait automatiquement les modèles en ML pour les comparer
anova(m0_Q3, m1_Q3, m2_Q3)

models_Q3 <- list(m0_Q3 = m0_Q3, m1_Q3 = m1_Q3, m2_Q3 = m2_Q3)

dir.create(here::here("FBI_Pilote", "figures", "LMM"), showWarnings = FALSE)
res_Q3 <- lapply(names(models_Q3), function(nm) {
  x <- models_Q3[[nm]]
  
  fig <- tryCatch({
    ggplot2::ggsave(here::here("FBI_Pilote", "figures", "LMM", paste0("diagnostic_", nm, "_LMM_FBI.png")),
                    plot = plot(check_model(x)),
                    width = 10, height = 12, dpi = 120)
    "ok"
  }, error = function(e) conditionMessage(e))
  
  # <-- 2. Calcul des moyennes marginales estimées (EMMs) avec Kenward-Roger
  emm_sync <- emmeans(x, ~ synchrony, pbkrtest.limit = 10000, lmer.df = "kenward-roger")
  
  list(figure       = fig,
       anova        = anova(x, ddf = "Kenward-Roger"),
       summary      = summary(x, ddf = "Kenward-Roger"),
       parameters   = model_parameters(x),
       boot_param   = model_parameters(x, bootstrap = TRUE, iterations = 1000),
       collinearity = tryCatch(check_collinearity(x), error = function(e) NA),
       singular     = isSingular(x),
       # <-- 3. Ajout des résultats emmeans à la liste
       emm          = summary(emm_sync),
       posthoc_all  = pairs(emm_sync, adjust = "tukey"), # Toutes les comparaisons 2 à 2 (21 paires)
       posthoc_ctrl = contrast(emm_sync, method = "trt.vs.ctrl", ref = 1, adjust = "dunnett")) # Vs condition "0" uniquement (6 paires)
})
names(res_Q3) <- names(models_Q3)

sapply(res_Q3, `[[`, "figure")   # "ok" pour chaque figure réussie
print(res_Q3)


#############################################################################################################
# LMM on Q4 #
#############################################################################################################
library(lmerTest)
library(qqplotr)
library(parameters)
library(performance)
library(emmeans)

# Model 1 : synchrony
m0_Q4 <- lmer(Q4 ~ synchrony + (1 | participants), data = FBI_pilote_Q, REML = TRUE)

# Model 2 : synchrony + Age
m1_Q4 <- lmer(Q4 ~ synchrony + Age_centered + (1 | participants), data = FBI_pilote_Q, REML = TRUE)

# Model 3 : synchrony + Age + CDS
m2_Q4 <- lmer(Q4 ~ synchrony + Age_centered + CDS + (1 | participants), data = FBI_pilote_Q, REML = TRUE)

# Note : anova(m0, m1, m2, m3) refait automatiquement les modèles en ML pour les comparer
anova(m0_Q4, m1_Q4, m2_Q4)

models_Q4 <- list(m0_Q4 = m0_Q4, m1_Q4 = m1_Q4, m2_Q4 = m2_Q4)

dir.create(here::here("FBI_Pilote", "figures", "LMM"), showWarnings = FALSE)
res_Q4 <- lapply(names(models_Q4), function(nm) {
  x <- models_Q4[[nm]]
  
  fig <- tryCatch({
    ggplot2::ggsave(here::here("FBI_Pilote", "figures", "LMM", paste0("diagnostic_", nm, "_LMM_FBI_Q1.png")),
                    plot = plot(check_model(x)),
                    width = 10, height = 12, dpi = 120)
    "ok"
  }, error = function(e) conditionMessage(e))
  
  # <-- 2. Calcul des moyennes marginales estimées (EMMs) avec Kenward-Roger
  emm_sync <- emmeans(x, ~ synchrony, pbkrtest.limit = 10000, lmer.df = "kenward-roger")
  
  list(figure       = fig,
       anova        = anova(x, ddf = "Kenward-Roger"),
       summary      = summary(x, ddf = "Kenward-Roger"),
       parameters   = model_parameters(x),
       boot_param   = model_parameters(x, bootstrap = TRUE, iterations = 1000),
       collinearity = tryCatch(check_collinearity(x), error = function(e) NA),
       singular     = isSingular(x),
       # <-- 3. Ajout des résultats emmeans à la liste
       emm          = summary(emm_sync),
       posthoc_all  = pairs(emm_sync, adjust = "tukey"), # Toutes les comparaisons 2 à 2 (21 paires)
       posthoc_ctrl = contrast(emm_sync, method = "trt.vs.ctrl", ref = 1, adjust = "dunnett")) # Vs condition "0" uniquement (6 paires)
})
names(res_Q4) <- names(models_Q4)

sapply(res_Q4, `[[`, "figure")   # "ok" pour chaque figure réussie
print(res_Q4)