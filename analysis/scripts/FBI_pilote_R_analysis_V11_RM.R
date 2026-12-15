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


FBI_pilote$synchrony <- factor(FBI_pilote$synchrony, levels=c("0", "150", "300", "450", "600", 
                                                              "750", "1000"))
FBI_pilote$participants <- factor(FBI_pilote$participants, levels=c("P1", "P2", "P3", "P4", 
                                                                    "P5", "P6", "P7", "P8", 
                                                                    "P9", "P10", "P11", "P12", 
                                                                    "P13", "P14", "P15", "P16",
                                                                    "P17"))
FBI_pilote$selfloc <- FBI_pilote$ball_pos_x.10-FBI_pilote$head_pos_x.10

selfloc <- FBI_pilote$selfloc
participants <- FBI_pilote$participants
trial <- FBI_pilote$Essai
synchrony <- as.factor(FBI_pilote$synchrony)


#############################################################################################################
# # Descriptive stats #
#############################################################################################################
multi_func <- function(x) {
  c(
    N = length(x),
    Valid = sum(!is.na(x)),
    Na = sum(is.na(x)),
    mean = mean(x, na.rm = TRUE),
    median = median(x, na.rm = TRUE),
    sd = sd(x, na.rm = TRUE),
    min = min(x, na.rm = TRUE),
    max = max(x, na.rm = TRUE)
  )
}

descriptives <- data.frame(
  row.names = (c("N", "Valid", "Na", "mean", "median", "sd", "min", "max")),
  do.call(cbind, tapply(selfloc, synchrony, multi_func))
)

library(psych)
describe(FBI_pilote$selfloc)

dist_selfloc <- c("selfloc")
distrib_selfloc <- lapply(dist_selfloc, function(x) {
  
  # Ajout de na.rm=TRUE au cas où vous auriez des données manquantes
  col_mean = mean(FBI_pilote[[x]], na.rm = TRUE)
  col_median = median(FBI_pilote[[x]], na.rm = TRUE)
  
  p <- ggplot(FBI_pilote, aes(x = .data[[x]])) +
    geom_histogram(aes(y = after_stat(density)), bins = 30, fill = "purple4", color = "white") +
    geom_density(fill = "grey", alpha = 0.5) +
    geom_vline(xintercept = col_mean, linetype = "dashed", color = "turquoise", linewidth = 1) +
    geom_vline(xintercept = col_median, linetype = "dotdash", color = "red", linewidth = 1) +
    labs(
      title = paste("Distribution of", x),
      x = "Value",
      y = "Density"
    ) + 
    theme_minimal()
  
  return(p)
})

distrib_selfloc

#############################################################################################################
#Effect of synchrony on self location #
#############################################################################################################
#Analysis#
#############################################################################################################
# Data aggregated per participant x synchrony (mean of the repeated trials, complete cases only)
FBI_pilote_agg <- FBI_pilote %>%
  dplyr::group_by(participants, synchrony) %>%
  dplyr::summarise(selfloc = mean(selfloc, na.rm = TRUE), .groups = "drop") %>%
  dplyr::group_by(participants) %>%
  dplyr::filter(dplyr::n_distinct(synchrony) == nlevels(synchrony)) %>%
  dplyr::ungroup() %>%
  droplevels()
dplyr::n_distinct(FBI_pilote_agg$participants)  # number of participants kept (complete cases)

# Repeated measures ANOVA selfloc <- synchrony
# Repeated measures ANOVA Assumptions
# Normal distirbution
hist(FBI_pilote_agg$selfloc, col="darkblue")
qqnorm(FBI_pilote_agg$selfloc)
qqline(FBI_pilote_agg$selfloc, col="red")
shapiro.test(FBI_pilote_agg$selfloc)
FBI_pilote_agg %>% dplyr::group_by(synchrony) %>% shapiro_test(selfloc)
describeBy(selfloc, group=synchrony)
# Sphericity (Mauchly's test, reported in the ANOVA output below)

# Repeated measures ANOVA
ANOVAselflocsync <- anova_test(data = FBI_pilote_agg, dv = selfloc, wid = participants, within = synchrony)
ANOVAselflocsync  # ANOVA table + Mauchly's test + Greenhouse-Geisser / Huynh-Feldt corrections
get_anova_table(ANOVAselflocsync, correction = "auto")  # GG correction applied only if sphericity is violated

library(rstatix)

# Post hoc pairwise paired t-tests
pwc <- FBI_pilote_agg %>%
  pairwise_t_test(
    selfloc ~ synchrony,
    paired = TRUE,
    p.adjust.method = "bonferroni"
  )
print(pwc, n=21)

# Optional: paired effect sizes (Cohen's d)
FBI_pilote_agg %>%
  cohens_d(FBI_pilote_agg$selfloc ~ FBI_pilote_agg$synchrony, paired = TRUE)

# MEttre au propre avec post hoc anova GG
wilcoxSLsync_clean <- wilcoxSLsync |>
  dplyr::select(.y., group1, group2, statistic, p, p.adj.signif)

wilcoxSLsync_final <- wilcoxSLsync_clean |>
  dplyr::rename(
    Variable = .y.,
    Groupe_1 = group1,
    Groupe_2 = group2,
    V = statistic,
    p_value = p,
    Significativity = p.adj.signif
  )|>
  mutate(
    V = round(V,3),
    p_value = round(p_value, 3)
  )

ft <- flextable(wilcoxSLsync_final)
ft <- autofit(ft)
doc <- read_docx()
doc <- body_add_flextable(doc, ft)
print(doc, target = here::here("FBI_Pilote", "tables", "wilcoxSLsync.docx"))

#############################################################################################################
#Plots#
#############################################################################################################
#Plot of selfloc <- sync#
#############################################################################################################  
#Group level#
#############################################################################################################  
global_selfloc <- ggline(subset(FBI_pilote,!is.na(selfloc)),
       x = "synchrony",
       y = "selfloc",
       color="turquoise4",
       linewidth = 1,
       point.size = 3,
       add = c("mean_sd") # add mean and standard deviation
) +
  coord_cartesian(ylim = c(0,3)) +
  labs(y = "Self Location (mean ± SD)", x = "Asynchrony delay (ms)")+
theme(
  axis.text = element_text(size=18),
  axis.title = element_text(size=22)
)
global_selfloc

#Save
ggsave(
  filename = "self_location_async_P1-17.png",
  path = here::here("FBI_Pilote", "figures"),
  plot = global_selfloc,           # le plot à sauvegarder
  width = 10,                  # largeur en pouces
  height = 8,                  # hauteur en pouces
  dpi = 300                    # résolution en dpi (300 pour publication)
)
  
    
#############################################################################################################
#Individual plots#
#############################################################################################################      
# Plot for each individual
indiv_plot_global <- 
  ggplot(FBI_pilote, aes(x = synchrony, y = selfloc, group = participants, colour = participants)) + 
  stat_summary(fun = mean, geom = "point") + # moyenne par participant 
  stat_summary(fun.data = mean_se, geom = "errorbar", width = 0.3) + # SE 
  stat_summary(fun = mean, geom = "line") + # ligne reliant les points 
  facet_wrap(~ participants) + 
  labs(x = "Asynchrony delay", y = "Self Location (mean ± SE)") + 
  theme_minimal()+
  theme(legend.position = "none")
indiv_plot_global

# Save
ggsave(
  filename = "indiv1_selfloc_P1-17.png",
  path = here::here("FBI_Pilote", "figures"),  
  plot = indiv_plot_global,           # le plot à sauvegarder
  width = 8,                  # largeur en pouces
  height = 8,                  # hauteur en pouces
  dpi = 300                    # résolution en dpi (300 pour publication)
)


################ Presentation alternative ####################
# Color palette
participants <- unique(FBI_pilote$participants)
couleurs <- hue_pal()(length(participants))
names(couleurs) <- participants

#Create one graph per participant
plots <- participants %>%
  set_names() %>%
  map(function(id) {
    ggplot(FBI_pilote %>% filter(participants == id),
           aes(x = synchrony, y = selfloc, group = 1)) +
      stat_summary(fun = mean, geom = "point", linewidth = 1.5, colour = couleurs[id]) +
      stat_summary(fun.data = mean_sd, geom = "errorbar", width = 0.2, colour = couleurs[id]) +
      stat_summary(fun = mean, geom = "line", linewidth = 0.5, colour = couleurs[id]) +
      scale_x_discrete(expand = c(0.05, 0.05)) + 
      labs(title = id) +
      theme_classic() +
      theme(
        axis.line = element_line(color="grey35", size=0.5),
        legend.position = "none",
        axis.title.x = element_blank(),
        axis.title.y = element_blank(),
        axis.text.x = element_text(size = 8),
        axis.text.y = element_text(size = 8),
        plot.title = element_text(size = 10, hjust = 0.5)
      )
  })


# Plot y limits
y_limits <- c(-1.5,3.5)
plots <- map(plots, ~ .x + coord_cartesian(ylim = y_limits) +
               theme(axis.text.x = element_text(size = 10), axis.text.y = element_text(size = 10)))


# Combine graphs
combined_plot <- wrap_plots(plots, ncol = 3)

# Global axis titles
final_plot <- combined_plot +
  plot_annotation(theme = theme(plot.margin = margin(5,5,5,5))) &
  labs(
    x = "Synchrony",
    y = "Self Location (mean ± SD)"
  )

# Display
final_plot

# Save
ggsave(
  filename = "indiv2_selfloc_p1-17.png",
  path = here::here("FBI_Pilote", "figures"),  
  plot = final_plot,           
  width = 8,                  
  height = 8,                 
  dpi = 300                   
)
  

#############################################################################################################
#Individual trials plots#
#############################################################################################################     
trial_plot <- ggplot(subset(FBI_pilote, !is.na(selfloc) & !is.na(Essai)), aes(x = synchrony, y = selfloc, group = Essai, colour = Essai)) +
  stat_summary(fun = mean, geom = "point", size = 1) +                     # moyenne par participant
  stat_summary(fun.data = mean_sd, geom = "errorbar", width = 0.1, linewidth = 0.75) +  # SD
  stat_summary(fun = mean, geom = "line", linewidth = 0.5) +                      # ligne reliant les points
  facet_wrap(~ participants) +
  labs(x = "Asynchrony Delay", y = "Self Location (mean ± SD)", colour = "Trial") +
  theme_minimal()
trial_plot

ggsave(
  filename = "trial_selfloc_p1-17.png",
  path = here::here("FBI_Pilote", "figures"),  
  plot = trial_plot,           
  width = 8,                  
  height = 8,                  
  dpi = 300)
    
  
    

#############################################################################################################
#Effect of synchrony x ball speed on self location #
#############################################################################################################
# Analysis #
#############################################################################################################
# 2way ANOVA synchrony x ball speed
syncspeed <- aov(selfloc ~ synchrony * ball_velocity, data=FBI_pilote)
summary(syncspeed)

posthoc <- TukeyHSD(syncspeed, which = "synchrony:ball_velocity")
posthoc


#############################################################################################################
# Plots #
#############################################################################################################
# Group Level #
############################################################################################################
syncball_plot <- ggline(subset(FBI_pilote,!is.na(ball_velocity)),
       x = "synchrony",
       y = "selfloc",
       color = "ball_velocity",
       linewidth = 1,
       point.size = 1.5,
       add = c("mean_sd") # add mean and standard error
) +
  labs(y = "Self Location (mean ± SD)",  x = "Asynchrony delay", color = "Ball velocity")+
  coord_cartesian(ylim = c(0, 3)) +
  scale_y_continuous(breaks = seq(0, 3, by = 0.5))+
  theme(
    legend.position = c(0.98, 0.98),  # position en haut à droite (coordonnées relatives)
    legend.justification = c("right", "top"), 
    legend.box = "vertical",          # place les éléments de la légende en colonne
    legend.background = element_rect(fill = "white", color = "grey80"), # optionnel
    legend.title = element_text(size=16),
    legend.text = element_text(size=14)
  ) +
  guides(color = guide_legend(ncol = 1))+
  theme(
    axis.text = element_text(size=18),
    axis.title = element_text(size=22)
  )

syncball_plot


ggsave(
  filename = "trial_speed_selfloc_p1-17.png",
  path = here::here("FBI_Pilote", "figures"),  
  plot = trial_plot,           
  width = 8,                  
  height = 8,                  
  dpi = 300                    
)

  
#############################################################################################################
# Individual plots #
#############################################################################################################
indiv_plot_sync_speed_1 <- 
  ggplot(subset(FBI_pilote, !is.na(selfloc)), aes(x = synchrony, y = selfloc, group = ball_velocity, colour = ball_velocity)) +
    stat_summary(fun = mean, geom = "point") +                     # moyenne par participant
    stat_summary(fun.data = mean_sd, geom = "errorbar", width = 0.3) +  # SD
    stat_summary(fun = mean, geom = "line") +                      # ligne reliant les points
    facet_wrap(~ participants) +
    labs(x = "Asynchrony delay", y = "Self Location (mean ± SE)", color = "Ball velocity") +
    theme_minimal()
indiv_plot_sync_speed_1

# Save 
ggsave(
  filename = "sync_speed_indiv_P1-17.png",
  path = here::here("FBI_Pilote", "figures"),
  plot = indiv_plot_sync_speed,           
  width = 10,                  
  height = 8,                  
  dpi = 300                    
)
          

#############################################################################################################
# Individual trial plots #
#############################################################################################################    
trial_sync_speed <- ggplot(subset(FBI_pilote, !is.na(selfloc) & !is.na(Essai)), 
         aes(x = synchrony, y = selfloc, colour = ball_velocity, group = interaction(Essai, ball_velocity))) +
    geom_line(linewidth = 0.5, alpha = 0.8) +  # une ligne par essai × vitesse
    geom_point(size = 1) +
    facet_wrap(~ participants) +
    labs(
      x = "Aynchrony delay",
      y = "Self Location",
      colour = "Ball Velocity"
    ) +
    theme_minimal()

trial_sync_speed

# Sauvegarder le plot
ggsave(
  filename = "trial_sync_speed_indiv_P1-17.png",
  path = here::here("FBI_Pilote", "figures"),
  plot = trial_sync_speed,           
  width = 10,                  
  height = 8,                  
  dpi = 300                    
)

    


#############################################################################################################
# ANALYSIS ON Z TRANSFORMED SELF LOCATION
#############################################################################################################
# Analysis on z-score transformed self location #
#############################################################################################################    
# Data transformation #
#############################################################################################################
# z scores transformation per speed
FBI_pilote_z <- subset(FBI_pilote, !is.na(selfloc))
  
# Normalization per individual
FBI_pilote_z$selfloc_z <- with(FBI_pilote_z, ave(selfloc, participants, ball_velocity, FUN = scale))

describe(FBI_pilote_z$selfloc_z)



col_mean <- mean(FBI_pilote_z$selfloc_z, na.rm = TRUE)
col_median <- median(FBI_pilote_z$selfloc_z, na.rm = TRUE)

distrib_selfloc_z <- ggplot(FBI_pilote_z, aes(x = selfloc_z)) +
  geom_histogram(aes(y = after_stat(density)), bins = 30, fill = "purple4", color = "white") +
  geom_density(fill = "grey", alpha = 0.5) +
  geom_vline(xintercept = col_mean, linetype = "dashed", color = "turquoise", linewidth = 1) +
  geom_vline(xintercept = col_median, linetype = "dotdash", color = "red", linewidth = 1) +
  labs(
    title = "Distribution of z transformed self location",
    x = "Value",
    y = "Density"
  ) + 
  theme_minimal()

distrib_selfloc_z


#############################################################################################################    
# Analysis of asynchrony effect on z-transformed self location #
#############################################################################################################
# Data aggregated per participant x synchrony (mean of the repeated trials, complete cases only)
FBI_pilote_z_agg <- FBI_pilote_z %>%
  dplyr::group_by(participants, synchrony) %>%
  dplyr::summarise(selfloc_z = mean(selfloc_z, na.rm = TRUE), .groups = "drop") %>%
  dplyr::group_by(participants) %>%
  dplyr::filter(dplyr::n_distinct(synchrony) == nlevels(synchrony)) %>%
  dplyr::ungroup() %>%
  droplevels()
dplyr::n_distinct(FBI_pilote_z_agg$participants)  # number of participants kept (complete cases)

# Repeated measures ANOVA Assumptions
# Normal distirbution
hist(FBI_pilote_z_agg$selfloc_z, col="darkblue")
qqnorm(FBI_pilote_z_agg$selfloc_z)
qqline(FBI_pilote_z_agg$selfloc_z, col="red")
shapiro.test(FBI_pilote_z_agg$selfloc_z)
FBI_pilote_z_agg %>% dplyr::group_by(synchrony) %>% shapiro_test(selfloc_z)
describeBy(x = FBI_pilote_z$selfloc_z, group = FBI_pilote_z$synchrony)
# Sphericity (Mauchly's test, reported in the ANOVA output below)

# Repeated measures ANOVA
ANOVAselflocsync_z <- anova_test(data = FBI_pilote_z_agg, dv = selfloc_z, wid = participants, within = synchrony)
ANOVAselflocsync_z  # ANOVA table + Mauchly's test + Greenhouse-Geisser / Huynh-Feldt corrections
get_anova_table(ANOVAselflocsync_z, correction = "auto")  # GG correction applied only if sphericity is violated


library(rstatix)

# Post hoc pairwise paired t-tests
pwc <- FBI_pilote_z_agg %>%
  pairwise_t_test(
    selfloc_z ~ synchrony,
    paired = TRUE,
    p.adjust.method = "bonferroni"
  )
print(pwc, n=21)

# Optional: paired effect sizes (Cohen's d)
FBI_pilote_agg %>%
  cohens_d(selfloc ~ synchrony, paired = TRUE)


###### Mettre au propre pour avoir anova post hocs GG
##### Export Wilcoxon (Friedman post hoc) results into word table ######
wilcoxSLsyncZ_clean <- wilcoxSLsyncZ |>
  dplyr::select(.y., group1, group2, statistic, p.adj, p.adj.signif)

wilcoxSLsyncZ_final <- wilcoxSLsyncZ_clean |>
  dplyr::rename(
    Variable = .y.,
    Groupe_1 = group1,
    Groupe_2 = group2,
    V = statistic,
    p_value = p.adj,
    Significativity = p.adj.signif
  )|>
  mutate(
    V = round(V,3),
    p_value = round(p_value, 3)
  )

ft <- flextable(wilcoxSLsyncZ_final)
ft <- autofit(ft)
doc <- read_docx()
doc <- body_add_flextable(doc, ft)
print(doc, target = here::here("FBI_Pilote", "tables", "wilcoxSLsyncZ.docx"))


#############################################################################################################    
# Plots of asynchrony effect on z-transformed self location #
#############################################################################################################    
# Group Level #
#############################################################################################################c 
z_selfloc <- ggline(FBI_pilote_z,
       x = "synchrony",
       y = "selfloc_z",
       color="cyan3",
       size = 1,
       point.size = 1.5,
       ylim = c(-2,2),
       add = c("mean_sd") # add mean and standard deviation
) +
  labs(y = "Z transformed Self Location (mean ± SD)",  x = "Aynchrony delay")+
  theme(
    axis.text = element_text(size=18),
    axis.title = element_text(size=22)
  )
z_selfloc

ggsave(
  path = here::here("FBI_pilote", "figures"),
  filename = "z_selfloc_p1-17.png",
  plot = z_selfloc,
  width = 10,
  height = 8,
  dpi = 300
)

#############################################################################################################    
# Plots of asynchrony x ball speed effect on z-transformed self location #
############################################################################################################# 
# Group Level #
#############################################################################################################
z_selfloc_speed <- ggline(subset(FBI_pilote_z,!is.na(ball_velocity)),
               x = "synchrony",
               y = "selfloc_z",
               color = "ball_velocity",
               linewidth = 1,
               point.size = 1.5,
               add = c("mean_sd") # add mean and standard deviation
) +
  labs(y = "Z transformed Self Location (mean ± SD)",  x = "Asynchrony delay", color = "Ball velocity")+
  coord_cartesian(ylim = c(-2, 2)) +
  scale_y_continuous(breaks = seq(-2, 2, by = 1), labels=comma)+
  theme(
    legend.position = c(0.98, 0.98),  # position en haut à droite (coordonnées relatives)
    legend.justification = c("right", "top"), 
    legend.box = "vertical",          # place les éléments de la légende en colonne
    legend.background = element_rect(fill = "white", color = "grey80"), # optionnel
    legend.title = element_text(size=16),
    legend.text = element_text(size=14)
  ) +
  guides(color = guide_legend(ncol = 1))+
  theme(
    axis.text = element_text(size=14),
    axis.title = element_text(size=18)
  )

z_selfloc_speed

ggsave(
  path = here::here("FBI_pilote", "figures"),
  filename = "z_selfloc_speed_p1-17.png",
  plot = z_selfloc_speed,
  width = 10,
  height = 8,
  dpi = 300
)
  
#############################################################################################################    
# Individual plots #
#############################################################################################################
indiv_z_sync_speed <- 
  ggplot(subset(FBI_pilote_z, !is.na(selfloc_z)), aes(x = synchrony, y = selfloc_z, group = ball_velocity, colour = ball_velocity)) +
  stat_summary(fun = mean, geom = "point") +                     # moyenne par participant
  stat_summary(fun.data = mean_sd, geom = "errorbar", width = 0.3) +  # SD
  stat_summary(fun = mean, geom = "line") +                      # ligne reliant les points
  facet_wrap(~ participants) +
  labs(x = "Synchrony", y = "Self Location (mean ± SD)") +
  theme_minimal()
indiv_z_sync_speed

ggsave(
  path = here::here("FBI_pilote", "figures"),
  filename = "indiv_z_sync_speed_p1-17.png",
  plot = indiv_z_sync_speed,
  width = 10,
  height = 8,
  dpi = 300
)




#############################################################################################################
# Questionnaires analysis #
#############################################################################################################
# Filter and reorganize dataset #
#############################################################################################################
FBI_pilote_Q <- dataset %>%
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
                                                                        "P13", "P14", "P15", "P16",
                                                                        "P17"))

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
# Descriptive Statistics #
#############################################################################################################
multi_func <- function(x) {
  c(
    N = length(x),
    Valid = sum(!is.na(x)),
    Na = sum(is.na(x)),
    mean = mean(x, na.rm = TRUE),
    median = median(x, na.rm = TRUE),
    sd = sd(x, na.rm = TRUE),
    min = min(x, na.rm = TRUE),
    max = max(x, na.rm = TRUE)
  )
}

#Descriptives stats questionnaires
descriptives_Q1 <- data.frame(
  row.names = (c("N", "Valid", "Na", "mean", "median", "sd", "min", "max")),
  do.call(cbind, tapply(Q1, sync, multi_func)))  

descriptives_Q2 <- data.frame(
  row.names = (c("N", "Valid", "Na", "mean", "median", "sd", "min", "max")),
  do.call(cbind, tapply(Q2, sync, multi_func)))  

descriptives_Q3 <- data.frame(
  row.names = (c("N", "Valid", "Na", "mean", "median", "sd", "min", "max")),
  do.call(cbind, tapply(Q3, sync, multi_func)))  

descriptives_Q4 <- data.frame(
  row.names = (c("N", "Valid", "Na", "mean", "median", "sd", "min", "max")),
  do.call(cbind, tapply(Q4, sync, multi_func)))  


#############################################################################################################
# Effect of synchrony on questionnaire #
#############################################################################################################
# Question 1 #
#############################################################################################################
# Data aggregated per participant x synchrony (mean of the repeated trials, complete cases only)
FBI_pilote_Q1_agg <- FBI_pilote_Q %>%
  dplyr::group_by(participants, synchrony) %>%
  dplyr::summarise(Q1 = mean(Q1, na.rm = TRUE), .groups = "drop") %>%
  dplyr::group_by(participants) %>%
  dplyr::filter(dplyr::n_distinct(synchrony) == nlevels(synchrony)) %>%
  dplyr::ungroup() %>%
  droplevels()
dplyr::n_distinct(FBI_pilote_Q1_agg$participants)  # number of participants kept (complete cases)

###### Repeated measures ANOVA Q1 <- synchrony ######
# Repeated measures ANOVA Assumptions
# Normal distirbution
hist(FBI_pilote_Q1_agg$Q1, col="darkblue")
qqnorm(FBI_pilote_Q1_agg$Q1)
qqline(FBI_pilote_Q1_agg$Q1, col="red")
shapiro.test(FBI_pilote_Q1_agg$Q1)
FBI_pilote_Q1_agg %>% dplyr::group_by(synchrony) %>% shapiro_test(Q1)
describeBy(x = FBI_pilote_Q1_agg$Q1, group = FBI_pilote_Q1_agg$synchrony)
# Sphericity (Mauchly's test, reported in the ANOVA output below)

# Repeated measures ANOVA
ANOVAselflocsync <- anova_test(data = FBI_pilote_Q1_agg, dv = Q1, wid = participants, within = synchrony)
ANOVAselflocsync  # ANOVA table + Mauchly's test + Greenhouse-Geisser / Huynh-Feldt corrections
get_anova_table(ANOVAselflocsync, correction = "auto")  # GG correction applied only if sphericity is violated

library(rstatix)

# Post hoc pairwise paired t-tests
pwc_Q1 <- FBI_pilote_Q1_agg %>%
  pairwise_t_test(
    Q1 ~ synchrony,
    paired = TRUE,
    p.adjust.method = "bonferroni"
  )
print(pwc_Q1, n=21)

# Optional: paired effect sizes (Cohen's d)
FBI_pilote_agg %>%
  cohens_d(selfloc ~ synchrony, paired = TRUE)


# Friedman test (non parametric repeated measures)
friedmanSLsync <- friedman.test(Q1 ~ synchrony | participants, data = FBI_pilote_Q1_agg)
friedmanSLsync

friedman_effsize(
  FBI_pilote_Q1_agg,
  Q1 ~ synchrony | participants,
  ci = TRUE,
  conf.level = 0.95,
  ci.type = "perc",
  nboot = 1000
)

wilcoxSLsync <- wilcox_test(Q1 ~ synchrony, data = FBI_pilote_Q1_agg, paired = TRUE, p.adjust.method="bonferroni")
print(wilcoxSLsync, n=30)

wilcoxSLsync <- wilcox_test(Q1 ~ synchrony, data = FBI_pilote_Q1_agg, paired = TRUE, p.adjust.method="none")
print(wilcoxSLsync, n=30)

wilcoxSLsync <- wilcox_test(Q1 ~ synchrony, data = FBI_pilote_Q1_agg, paired = TRUE, p.adjust.method="fdr")
print(wilcoxSLsync, n=30)

#############################################################################################################
# Question 2 #
#############################################################################################################
# Data aggregated per participant x synchrony (mean of the repeated trials, complete cases only)
FBI_pilote_Q2_agg <- FBI_pilote_Q %>%
  dplyr::group_by(participants, synchrony) %>%
  dplyr::summarise(Q2 = mean(Q2, na.rm = TRUE), .groups = "drop") %>%
  dplyr::group_by(participants) %>%
  dplyr::filter(dplyr::n_distinct(synchrony) == nlevels(synchrony)) %>%
  dplyr::ungroup() %>%
  droplevels()
dplyr::n_distinct(FBI_pilote_Q2_agg$participants)  # number of participants kept (complete cases)

# Repeated measures ANOVA Assumptions
# Normal distirbution
hist(FBI_pilote_Q2_agg$Q2, col="darkblue")
qqnorm(FBI_pilote_Q2_agg$Q2)
qqline(FBI_pilote_Q2_agg$Q2, col="red")
shapiro.test(FBI_pilote_Q2_agg$Q2)
FBI_pilote_Q2_agg %>% dplyr::group_by(synchrony) %>% shapiro_test(Q2)
describeBy(x = FBI_pilote_Q2_agg$Q2, group = FBI_pilote_Q2_agg$synchrony)
# Sphericity (Mauchly's test, reported in the ANOVA output below)

# Repeated measures ANOVA
ANOVAselflocsync <- anova_test(data = FBI_pilote_Q2_agg, dv = Q2, wid = participants, within = synchrony)
ANOVAselflocsync  # ANOVA table + Mauchly's test + Greenhouse-Geisser / Huynh-Feldt corrections
get_anova_table(ANOVAselflocsync, correction = "auto")  # GG correction applied only if sphericity is violated


# Post hoc pairwise paired t-tests
pwc_Q2 <- FBI_pilote_Q2_agg %>%
  pairwise_t_test(
    Q2 ~ synchrony,
    paired = TRUE,
    p.adjust.method = "bonferroni"
  )
print(pwc_Q2, n=21)


# Friedman test (non parametric repeated measures)
friedmanSLsync <- friedman.test(Q2 ~ synchrony | participants, data = FBI_pilote_Q2_agg)
friedmanSLsync

friedman_effsize(
  FBI_pilote_Q2_agg,
  Q2 ~ synchrony | participants,
  ci = TRUE,
  conf.level = 0.95,
  ci.type = "perc",
  nboot = 1000
)

wilcoxSLsync <- wilcox_test(Q2 ~ synchrony, data = FBI_pilote_Q2_agg, paired = TRUE, p.adjust.method="bonferroni")
print(wilcoxSLsync, n=30)

wilcoxSLsync <- wilcox_test(Q2 ~ synchrony, data = FBI_pilote_Q2_agg, paired = TRUE, p.adjust.method="none")
print(wilcoxSLsync, n=30)

wilcoxSLsync <- wilcox_test(Q2 ~ synchrony, data = FBI_pilote_Q2_agg, paired = TRUE, p.adjust.method="fdr")
print(wilcoxSLsync, n=30)
  

#############################################################################################################
# Question 3 #
#############################################################################################################
# Data aggregated per participant x synchrony (mean of the repeated trials, complete cases only)
FBI_pilote_Q3_agg <- FBI_pilote_Q %>%
  dplyr::group_by(participants, synchrony) %>%
  dplyr::summarise(Q3 = mean(Q3, na.rm = TRUE), .groups = "drop") %>%
  dplyr::group_by(participants) %>%
  dplyr::filter(dplyr::n_distinct(synchrony) == nlevels(synchrony)) %>%
  dplyr::ungroup() %>%
  droplevels()
dplyr::n_distinct(FBI_pilote_Q3_agg$participants)  # number of participants kept (complete cases)

# Repeated measures ANOVA Assumptions
# Normal distirbution
hist(FBI_pilote_Q3_agg$Q3, col="darkblue")
qqnorm(FBI_pilote_Q3_agg$Q3)
qqline(FBI_pilote_Q3_agg$Q3, col="red")
shapiro.test(FBI_pilote_Q3_agg$Q3)
FBI_pilote_Q3_agg %>% dplyr::group_by(synchrony) %>% shapiro_test(Q3)
describeBy(x = FBI_pilote_Q3_agg$Q3, group = FBI_pilote_Q3_agg$synchrony)
# Sphericity (Mauchly's test, reported in the ANOVA output below)

# Repeated measures ANOVA
ANOVAselflocsync <- anova_test(data = FBI_pilote_Q3_agg, dv = Q3, wid = participants, within = synchrony)
ANOVAselflocsync  # ANOVA table + Mauchly's test + Greenhouse-Geisser / Huynh-Feldt corrections
get_anova_table(ANOVAselflocsync, correction = "auto")  # GG correction applied only if sphericity is violated

# Friedman test (non parametric repeated measures)
friedmanSLsync <- friedman.test(Q3 ~ synchrony | participants, data = FBI_pilote_Q3_agg)
friedmanSLsync

friedman_effsize(
  FBI_pilote_Q3_agg,
  Q3 ~ synchrony | participants,
  ci = TRUE,
  conf.level = 0.95,
  ci.type = "perc",
  nboot = 1000
)

wilcoxSLsync <- wilcox_test(Q3 ~ synchrony, data = FBI_pilote_Q3_agg, paired = TRUE, p.adjust.method="bonferroni")
print(wilcoxSLsync, n=30)

wilcoxSLsync <- wilcox_test(Q3 ~ synchrony, data = FBI_pilote_Q3_agg, paired = TRUE, p.adjust.method="none")
print(wilcoxSLsync, n=30)

wilcoxSLsync <- wilcox_test(Q3 ~ synchrony, data = FBI_pilote_Q3_agg, paired = TRUE, p.adjust.method="fdr")
print(wilcoxSLsync, n=30)


#############################################################################################################
# Question 4 #
#############################################################################################################
# Data aggregated per participant x synchrony (mean of the repeated trials, complete cases only)
FBI_pilote_Q4_agg <- FBI_pilote_Q %>%
  dplyr::group_by(participants, synchrony) %>%
  dplyr::summarise(Q4 = mean(Q4, na.rm = TRUE), .groups = "drop") %>%
  dplyr::group_by(participants) %>%
  dplyr::filter(dplyr::n_distinct(synchrony) == nlevels(synchrony)) %>%
  dplyr::ungroup() %>%
  droplevels()
dplyr::n_distinct(FBI_pilote_Q4_agg$participants)  # number of participants kept (complete cases)

# Repeated measures ANOVA Assumptions
# Normal distirbution
hist(FBI_pilote_Q4_agg$Q4, col="darkblue")
qqnorm(FBI_pilote_Q4_agg$Q4)
qqline(FBI_pilote_Q4_agg$Q4, col="red")
shapiro.test(FBI_pilote_Q4_agg$Q4)
FBI_pilote_Q4_agg %>% dplyr::group_by(synchrony) %>% shapiro_test(Q4)
describeBy(x = FBI_pilote_Q4_agg$Q4, group = FBI_pilote_Q4_agg$synchrony)
# Sphericity (Mauchly's test, reported in the ANOVA output below)

# Repeated measures ANOVA
ANOVAselflocsync <- anova_test(data = FBI_pilote_Q4_agg, dv = Q4, wid = participants, within = synchrony)
ANOVAselflocsync  # ANOVA table + Mauchly's test + Greenhouse-Geisser / Huynh-Feldt corrections
get_anova_table(ANOVAselflocsync, correction = "auto")  # GG correction applied only if sphericity is violated

# Friedman test (non parametric repeated measures)
friedmanSLsync <- friedman.test(Q4 ~ synchrony | participants, data = FBI_pilote_Q4_agg)
friedmanSLsync

friedman_effsize(
  FBI_pilote_Q4_agg,
  Q4 ~ synchrony | participants,
  ci = TRUE,
  conf.level = 0.95,
  ci.type = "perc",
  nboot = 1000
)

wilcoxSLsync <- wilcox_test(Q4 ~ synchrony, data = FBI_pilote_Q4_agg, paired = TRUE, p.adjust.method="bonferroni")
print(wilcoxSLsync, n=30)

wilcoxSLsync <- wilcox_test(Q4 ~ synchrony, data = FBI_pilote_Q4_agg, paired = TRUE, p.adjust.method="none")
print(wilcoxSLsync, n=30)

wilcoxSLsync <- wilcox_test(Q4 ~ synchrony, data = FBI_pilote_Q4_agg, paired = TRUE, p.adjust.method="fdr")
print(wilcoxSLsync, n=30)


#############################################################################################################
# Plots of effect of asynchrony on questionnaire #
#############################################################################################################
# Group Level #
#############################################################################################################
# Question 1 #
#############################################################################################################
global_Q1 <- ggline(FBI_pilote_Q,
                         x = "synchrony",
                         y = "Q1",
                          ylim=c(0,10),
                         color="blue4",
                         linewidth = 1,
                         point.size = 1.5,
                         add = c("mean_sd") 
) +
  labs(y = "Question 1", x = "Asynchrony delay")+
  theme(
    axis.text = element_text(size=18),
    axis.title = element_text(size=22)
  )

global_Q1

#Save
ggsave(
  path = here::here("FBI_Pilote", "figures"),
  filename = "global_Q1_P1-15.png",
  plot = global_Q1,           # le plot à sauvegarder
  width = 10,                  # largeur en pouces
  height = 8,                  # hauteur en pouces
  dpi = 300                    # résolution en dpi (300 pour publication)
)


#############################################################################################################
# Question 2 #
#############################################################################################################
global_Q2 <- ggline(FBI_pilote_Q,
                    x = "synchrony",
                    y = "Q2",
                    ylim=c(0,10),
                    color="cyan4",
                    linewidth = 1,
                    point.size = 1.5,
                    add = c("mean_sd")
) +
  labs(y = "Question 2", x = "Asynchrony delay")+
  theme(
    axis.text = element_text(size=18),
    axis.title = element_text(size=22)
  )
global_Q2

#Save
ggsave(
  path = here::here("FBI_Pilote", "figures"),
  filename = "global_Q2_P1-15.png",
  plot = global_Q2,           # le plot à sauvegarder
  width = 10,                  # largeur en pouces
  height = 8,                  # hauteur en pouces
  dpi = 300                    # résolution en dpi (300 pour publication)
)



#############################################################################################################
# Question 3 #
############################################################################################################# 
global_Q3 <- ggline(FBI_pilote_Q,
                    x = "synchrony",
                    y = "Q3",
                    ylim=c(0,10),
                    color="green4",
                    linewidth = 1,
                    point.size = 1.5,
                    add = c("mean_sd")
) +
  labs(y = "Question 3", x = "Asynchrony delay")+
  theme(
    axis.text = element_text(size=18),
    axis.title = element_text(size=22)
  )
global_Q3

#Save
ggsave(
  path = here::here("FBI_Pilote", "figures"),
  filename = "global_Q3_P1-15.png",
  plot = global_Q3,           # le plot à sauvegarder
  width = 10,                  # largeur en pouces
  height = 8,                  # hauteur en pouces
  dpi = 300                    # résolution en dpi (300 pour publication)
)


#############################################################################################################
# Question 4 #
############################################################################################################# 
global_Q4 <- ggline(FBI_pilote_Q,
                  x = "synchrony",
                  y = "Q4",
                  color="darkolivegreen4",
                  linewidth = 1,
                  point.size = 1.5,
                  add = c("mean_sd")
) +
labs(y = "Question 4", x = "Synchrony delay")+
scale_y_continuous(breaks = seq(0, 11, by = 1))+
theme(
  axis.text = element_text(size=18),
  axis.title = element_text(size=22)
)
global_Q4

#Save
ggsave(
  path = here::here("FBI_Pilote", "figures"),
  filename = "global_Q4_P1-15.png",
  plot = global_Q4,           # le plot à sauvegarder
  width = 10,                  # largeur en pouces
  height = 8,                  # hauteur en pouces
  dpi = 300                    # résolution en dpi (300 pour publication)
)


#############################################################################################################
# Individual plots #
#############################################################################################################
# Question 1 #
#############################################################################################################
Q1_indiv_plot <- ggplot(FBI_pilote_Q, aes(x = synchrony, y = Q1, group = participants, colour = participants)) + 
  stat_summary(fun = mean, geom = "point") + # moyenne par participant 
  stat_summary(fun.data = mean_sd, geom = "errorbar", width = 0.3) + # SD 
  stat_summary(fun = mean, geom = "line") + # ligne reliant les points 
  facet_wrap(~ participants) + 
  labs(x = "Synchrony", y = "Q1") + 
  theme_minimal()+
  theme(legend.position = "none")
Q1_indiv_plot

# Save
ggsave(
  filename = "indiv_Q1.png",
  path = here::here("FBI_Pilote", "figures"),
  plot = Q1_indiv_plot,           # le plot à sauvegarder
  width = 12,                  # largeur en pouces
  height = 8,                  # hauteur en pouces
  dpi = 300                    # résolution en dpi (300 pour publication)
)

  
#############################################################################################################
# Question 2 #
#############################################################################################################
Q2_indiv_plot <- ggplot(FBI_pilote_Q, aes(x = synchrony, y = Q2, group = participants, colour = participants)) + 
    stat_summary(fun = mean, geom = "point") + # moyenne par participant 
    stat_summary(fun.data = mean_se, geom = "errorbar", width = 0.3) + # SE 
    stat_summary(fun = mean, geom = "line") + # ligne reliant les points 
    facet_wrap(~ participants) + 
    labs(x = "Synchrony", y = "Q2") + 
    theme_minimal()+
    theme(legend.position = "none")

Q2_indiv_plot
  
# Save
ggsave(
  filename = "indiv_Q2.png",
  path = here::here("FBI_Pilote", "figures"),
  plot = Q2_indiv_plot,           # le plot à sauvegarder
  width = 12,                  # largeur en pouces
  height = 8,                  # hauteur en pouces
  dpi = 300                    # résolution en dpi (300 pour publication)
)

#############################################################################################################
# Question 3 #
#############################################################################################################
Q3_indiv_plot  <- ggplot(FBI_pilote_Q, aes(x = synchrony, y = Q3, group = participants, colour = participants)) + 
  stat_summary(fun = mean, geom = "point") + # moyenne par participant 
  stat_summary(fun.data = mean_se, geom = "errorbar", width = 0.3) + # SE 
  stat_summary(fun = mean, geom = "line") + # ligne reliant les points 
  facet_wrap(~ participants) + 
  labs(x = "Synchrony", y = "Q3") + 
  theme_minimal()+
  theme(legend.position = "none")
Q3_indiv_plot

# Save
ggsave(
  filename = "indiv_Q3.png",
  path = here::here("FBI_Pilote", "figures"),
  plot = Q3_indiv_plot,           # le plot à sauvegarder
  width = 12,                  # largeur en pouces
  height = 8,                  # hauteur en pouces
  dpi = 300                    # résolution en dpi (300 pour publication)
)

  
#############################################################################################################
# Question 4 #
#############################################################################################################  
  # Plot for each individual
Q4_indiv_plot <-  ggplot(FBI_pilote_Q, aes(x = synchrony, y = Q4, group = participants, colour = participants)) + 
    stat_summary(fun = mean, geom = "point") + # moyenne par participant 
    stat_summary(fun.data = mean_se, geom = "errorbar", width = 0.3) + # SE 
    stat_summary(fun = mean, geom = "line") + # ligne reliant les points 
    facet_wrap(~ participants) + 
    labs(x = "Synchrony", y = "Q4") + 
    theme_minimal()+
    theme(legend.position = "none")
Q4_indiv_plot 

# Save
ggsave(
  filename = "indiv_Q4.png",
  path = here::here("FBI_Pilote", "figures"),
  plot = Q4_indiv_plot,           # le plot à sauvegarder
  width = 12,                  # largeur en pouces
  height = 8,                  # hauteur en pouces
  dpi = 300                    # résolution en dpi (300 pour publication)
)

  
  
#############################################################################################################
# Analysis of Asynchrony Detection #
#############################################################################################################
# Filter and reorganize dataset #
#############################################################################################################
FBI_pilote_2 <- dataset %>%
  filter(
    participants %in% c("P1", "P2", "P3", "P4", "P5", "P6", "P7", "P8", "P9", "P10", "P11", 
                        "P12", "P13", "P14", "P15", "P16"),
    synchrony %in% c("0_short", "150_short", "300_short", "450_short", "600_short", "750_short", "1000_short"),
    !is.na(perceptionofsynchrony)
  ) %>%
  droplevels()  
FBI_pilote_2$synchrony <- factor(FBI_pilote_2$synchrony, 
                                 levels=c("0_short", "150_short", "300_short", "450_short", "600_short", "750_short", "1000_short"),
                                 labels = c("0", "150", "300", "450", "600", "750", "1000"))
FBI_pilote_2$participants <- factor(FBI_pilote_2$participants, levels=c("P1", "P2", "P3", "P4",
                                                                        "P5", "P6", "P7", "P8",
                                                                        "P9", "P10", "P11", "P12",
                                                                        "P13", "P14", "P15", "P16"))
FBI_pilote_2$perceptionofsynchrony <- as.numeric(as.character(FBI_pilote_2$perceptionofsynchrony))

  
  
#############################################################################################################
# Plot of asynchrony perception #
#############################################################################################################
# Group Level
#############################################################################################################
global_perc_sync <- ggplot(FBI_pilote_2, aes(synchrony, perceptionofsynchrony)) + 
  stat_summary(fun = mean, geom='bar',  fill="orchid4") +
  stat_summary(fun.data = mean_sd, geom='errorbar', width = 0.2, color="black") +
  labs(y = "Proportion of 'synchronous' response", x = "Asynchrony delay")+
  theme_minimal()+
  theme(
    axis.text = element_text(size=14),
    axis.title = element_text(size=20))
  
    
global_perc_sync

# Save
ggsave(
  filename = "global_async_perc_P1-15.png",
  path = here::here("FBI_Pilote", "figures"),
  plot = global_perc_sync,          
  width = 12,                  
  height = 8,                  
  dpi = 300                    
)

############################################################################################################
# Individual Level
#############################################################################################################
indiv_perc_sync <- ggplot(
    FBI_pilote_2,
    aes(x = synchrony, y = perceptionofsynchrony, fill = participants)
  ) + 
    geom_col() +
    scale_fill_hue() +
    scale_y_continuous(
      limits = c(0, 1),
      breaks = c(0, 1),
      labels = c("No", "Yes")
    ) +
    labs(
      y = "Synchronous response",
      x = "Asynchrony delay"
    ) +
    facet_wrap(~ participants) + 
    theme_minimal() +
    theme(
      legend.position = "none",
      axis.text = element_text(size = 10),
      axis.title = element_text(size = 16)
    )

indiv_perc_sync

# Save
ggsave(
  filename = "indiv_async_perc_P1-15.png",
  path = here::here("FBI_Pilote", "figures"),
  plot = indiv_perc_sync,          
  width = 12,                  
  height = 8,                  
  dpi = 300                    
)

#############################################################################################################
# Individual plot for P15 (3 repetitions) #
#############################################################################################################
# Filter and reorganize dataset
FBI_pilote_P15 <- dataset %>%
  filter(
    participants %in% c("P15"),
    synchrony %in% c("0_short", "150_short", "300_short", "450_short", "600_short", "750_short", "1000_short"),
    !is.na(perceptionofsynchrony)
  ) %>%
  droplevels()  
FBI_pilote_P15$synchrony <- factor(FBI_pilote_P15$synchrony, 
                                 levels=c("0_short", "150_short", "300_short", "450_short", "600_short", "750_short", "1000_short"),
                                 labels = c("0", "150", "300", "450", "600", "750", "1000"))
FBI_pilote_P15$participants <- factor(FBI_pilote_P15$participants, levels=c("P15"))
FBI_pilote_P15$perceptionofsynchrony <- as.numeric(as.character(FBI_pilote_P15$perceptionofsynchrony))

perc_sync_P15 <- ggplot(FBI_pilote_P15, aes(synchrony, perceptionofsynchrony)) + 
  stat_summary(fun = mean, geom='bar',  fill="pink3") +
  stat_summary(fun.data=mean_sd, geom="errorbar", width=0.2, color = "black")
  labs(y = "Proportion of 'synchronous' response", x = "Asynchrony delay")+
  theme_minimal()+
  theme(
    axis.text = element_text(size=14),
    axis.title = element_text(size=20))

perc_sync_P15

# Save
ggsave(
  filename = "async_perc_P15.png",
  path = here::here("FBI_Pilote", "figures"),
  plot = global_perc_sync,          
  width = 12,                  
  height = 8,                  
  dpi = 300                    
)

#############################################################################################################
# Individual plot for P16 (3 repetitions) #
#############################################################################################################
# Filter and reorganize dataset
FBI_pilote_P16 <- dataset %>%
  filter(
    participants %in% c("P16"),
    synchrony %in% c("0_short", "150_short", "300_short", "450_short", "600_short", "750_short", "1000_short"),
    !is.na(perceptionofsynchrony)
  ) %>%
  droplevels()  
FBI_pilote_P16$synchrony <- factor(FBI_pilote_P16$synchrony, 
                                   levels=c("0_short", "150_short", "300_short", "450_short", "600_short", "750_short", "1000_short"),
                                   labels = c("0", "150", "300", "450", "600", "750", "1000"))
FBI_pilote_P16$participants <- factor(FBI_pilote_P16$participants, levels=c("P15"))
FBI_pilote_P16$perceptionofsynchrony <- as.numeric(as.character(FBI_pilote_P16$perceptionofsynchrony))

perc_sync_P16 <- ggplot(FBI_pilote_P16, aes(synchrony, perceptionofsynchrony)) + 
  stat_summary(fun = mean, geom='bar',  fill="pink3") +
  stat_summary(fun.data=mean_sd, geom="errorbar", width=0.2, color = "black")
labs(y = "Proportion of 'synchronous' response", x = "Asynchrony delay")+
  theme_minimal()+
  theme(
    axis.text = element_text(size=14),
    axis.title = element_text(size=20))

perc_sync_P16

# Save
ggsave(
  filename = "async_perc_P16.png",
  path = here::here("FBI_Pilote", "figures"),
  plot = global_perc_sync,          
  width = 12,                  
  height = 8,                  
  dpi = 300                    
)

#############################################################################################################
#Forest plots#
#############################################################################################################
#Forest plot : délais d'asynchronie (lignes) x questions (colonnes)#
# À placer APRÈS la préparation de FBI_pilote_Q (filtrage + conversion numérique)
#############################################################################################################
library(tidyverse)

# -----------------------------------------------------
q_cols <- c("Q1", "Q2", "Q3", "Q4")

# Intitulés affichés en tête de colonne (dans le même ordre que q_cols)
q_labels <- c(
  Q1 = "Q1: Identification to avatar",
  Q2 = "Q2: Avatar drifts towards body",
  Q3 = "Q3: Body drifts towards avatar",
  Q4 = "Q4: Location in virtual scene"
)

q_colors <- c(Q1 = "royalblue3", Q2 = "navyblue", Q3 = "dodgerblue4", Q4 = "slateblue")

err_type    <- "sd"         # "sd" = écart type ; "se" = erreur standard
x_range     <- c(-2, 12)    # limites de l'axe (élargies pour ne pas tronquer les barres)
ref_line    <- 5            # ligne pointillée verticale (milieu de l'échelle 0-10)
wrap_width  <- 30           # nb de caractères avant retour à la ligne des intitulés
col_width <- 2
unit_label  <- " ms"        # suffixe des délais ("" pour aucun)
connect_means <- TRUE       # relier les moyennes pour voir la progression

# ---- 2. Moyenne et écart type par délai x question ---------------------------
n_q <- length(q_cols)
n_d <- nlevels(FBI_pilote_Q$synchrony)

# Délais : 0 en haut, plus grand délai en bas
d_key <- tibble(
  synchrony = levels(FBI_pilote_Q$synchrony),
  d_index   = n_d:1,
  d_label   = paste0(synchrony, unit_label)
)

# Intitulés des colonnes (retour à la ligne automatique)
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

# Bandes grises une ligne sur deux (le premier délai est gris)
bands <- d_key %>%
  dplyr::filter((n_d - d_index) %% 2 == 0) %>%
  dplyr::transmute(ymin = d_index - 0.5, ymax = d_index + 0.5)

# ---- 3. Graphique -----------------------------------------------------------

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
    x = paste0("Score (mean ± ", toupper(err_type), ")"),
    y = "Asynchrony delay"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    panel.grid      = element_blank(),
    axis.line.x     = element_line(colour = "black", size=0.2),
    axis.ticks.x    = element_line(colour = "black", size=0.2),
    axis.text     = element_text(colour = "black", size = 15),
    strip.text      = element_text(face = "bold", size = 17, lineheight = 0.95),
    panel.spacing.x = unit(1.2, "lines"),
    axis.title      = element_text(size = 17)
  )

forest_Q

# ---- 4. Sauvegarde ----------------------------------------------------------
ggsave(
  path = here::here("FBI_Pilote", "figures"),
  filename = "forest_plot_questions_FBI_P1-15.png",
  plot     = forest_Q,
  width    = col_width * n_q + 3,
  height   = 0.7 * n_d + 2,
  dpi      = 300
)

#############################################################################################################
#Forest plot : Questions en lignes (vertical) x Délais en colonnes (horizontal)#
#############################################################################################################
library(tidyverse)

# ---- 1. PRÉPARATION DES DONNÉES ET REPERES -----------------------------------

q_cols <- c("Q1", "Q2", "Q3", "Q4")

q_labels <- c(
  Q1 = "Q1: Identification \nto avatar",
  Q2 = "Q2: Avatar drifts \ntowards body",
  Q3 = "Q3: Body drifts \ntowards avatar",
  Q4 = "Q4: Location in \nvirtual scene"
)

q_colors <- c(Q1 = "royalblue3", Q2 = "navyblue", Q3 = "dodgerblue4", Q4 = "slateblue")

err_type      <- "sd"         # "sd" = écart type ; "se" = erreur standard
y_range       <- c(-1, 11)    # limites ajustées pour l'axe des scores (Y)
ref_line      <- 5            # ligne pointillée horizontale (milieu de l'échelle)
unit_label    <- " ms"        # suffixe des délais
connect_means <- TRUE        # relier les moyennes

n_q <- length(q_cols)
n_d <- nlevels(FBI_pilote_Q$synchrony)

# Indexation des délais de gauche à droite sur l'axe X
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

# Bandes grises verticales alternées pour chaque délai
bands <- d_key %>%
  dplyr::filter(d_index %% 2 == 1) %>%
  dplyr::transmute(xmin = d_index - 0.5, xmax = d_index + 0.5)

# ---- 2. GRAPHIQUE FACETTÉ PAR LIGNES (question ~ .) --------------------------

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
  # Disposer les questions en LIGNES (empilées verticalement)
  facet_grid(question ~ ., labeller = labeller(question = q_labels)) +
  labs(
    x = "Asynchrony delay",
    y = paste0("Score (mean ± ", toupper(err_type), ")")
  ) +
  theme_minimal(base_size = 14) +
  theme(
    panel.grid      = element_blank(),
    axis.line       = element_line(colour = "black", linewidth = 0.2),
    axis.ticks      = element_line(colour = "black", linewidth = 0.2),
    axis.text       = element_text(colour = "black", size = 15),
    strip.text.y    = element_text(face = "bold", size = 17, angle = 0, hjust = 0), # Titres des facettes horizontaux à droite
    panel.spacing.y = unit(0.8, "lines"),
    axis.title      = element_text(size = 17)
  )

inv_forest_Q

# ---- 3. SAUVEGARDE AJUSTÉE ---------------------------------------------------
ggsave(
  path = here::here("FBI_Pilote", "figures"),
  filename = "inv_forest_plot_questions_FBI_P1-15.png",
  plot     = inv_forest_Q,
  width    = 10,
  height   = 1.5 * n_q + 1, # Hauteur dynamique basée sur le nombre de questions
  dpi      = 300
)


#############################################################################################################
# Simulated "Self location drift" plots#
#############################################################################################################
# All simulated #
#############################################################################################################
library(tidyverse)

# ---- 1. VALEURS À REMPLIR (une colonne par courbe, une ligne par délai) ------
df_wide <- tibble(
  delay      = c(0,   150,  300, 450, 600, 750, 1000),
  `PPPD` = c(2,   1.91, 1.6, 1.0, 0.4, 0,   0),
  `Other chronic dizziness` = c(2,   1.8,  1.4, 0.7, 0.2, 0,   0),
  `Control` = c(2,   1.8,  1.2, 0.6, 0.1, 0,   0)
)

# ---- 2. Réglages ------------------------------------------------------------

y_max         <- 2                             # maximum de l'axe
y_breaks      <- c(0, 0.5, 1, 1.5, 2)                    # graduations
unit_label    <- " ms"                         # suffixe des délais ("" pour aucun)
offset_step   <- 0.05                          # léger décalage horizontal entre séries (0 = aucun)
y_label       <- "Self location"

series_names  <- setdiff(names(df_wide), "delay")
series_colors <- setNames(c("magenta4", "mediumpurple4", "turquoise4"), series_names)

# ---- 3. Mise en forme longue ------------------------------------------------

delays  <- df_wide$delay
offsets <- setNames(
  (seq_along(series_names) - mean(seq_along(series_names))) * offset_step,
  series_names
)

df <- df_wide %>%
  pivot_longer(-delay, names_to = "series", values_to = "value") %>%
  dplyr::mutate(
    series = factor(series, levels = series_names),
    x      = match(delay, delays) + unname(offsets[as.character(series)])
  )

# ---- 4. Graphique -----------------------------------------------------------

drift_plot <- ggplot(df, aes(x = x, y = value, colour = series, group = series)) +
  geom_line(linewidth = 1, alpha = 0.8) +
  geom_point(size = 3.5) +
  scale_colour_manual(values = series_colors, name = NULL) +
  scale_x_continuous(breaks = seq_along(delays),
                     labels = paste0(delays, unit_label),
                     expand = expansion(add = 0.5)) +
  scale_y_continuous(limits = c(0, y_max), breaks = y_breaks,
                     expand = expansion(mult = 0.04)) +
  labs(x = "Asynchrony delay", y = y_label) +
  theme_minimal(base_size = 14) +
  theme(
    panel.grid      = element_blank(),
    axis.line       = element_line(colour = "black", linewidth = 0.2),
    axis.ticks      = element_line(colour = "black"),
    axis.text       = element_text(colour = "black", size = 15),
    axis.title      = element_text(size = 17),
    legend.position = "top",
    legend.text     = element_text(size = 17)
  )

drift_plot

# ---- 5. Sauvegarde ----------------------------------------------------------
ggsave(
  path = here::here("FBI_Pilote", "figures"),
  filename = "simulated_drift_curve.png",
  plot     = drift_plot,
  width    = 9,
  height   = 5.5,
  dpi      = 300
)



#############################################################################################################
#Controls from pilot + patients simulated#
#############################################################################################################
library(tidyverse)

# ---- 1. VALEURS (une table par groupe : moyenne, écart type, N par délai) ----

delays <- c(0, 150, 300, 450, 600, 750, 1000)

# Contrôles : valeurs réelles du pilote
controls <- tibble(
  delay = delays,
  mean  = c(1.6186077, 1.377407, 1.3813196, 1.232527, 1.229072, 1.252720, 1.048361),
  sd    = c(0.8924948, 1.066772, 0.9626601, 1.068933, 1.099227, 1.237965, 1.175209),
  n     = 40
)

# Autres patients (INVENTÉ) : niveau intermédiaire, déclin modéré (incertitude sensorielle)
other_patients <- tibble(
  delay = delays,
  mean  = c(1.95, 1.82, 1.70, 1.58, 1.46, 1.35, 1.25),
  sd    = c(0.95, 1.05, 1.05, 1.10, 1.15, 1.20, 1.20),
  n     = 20
)

# PPPD (INVENTÉ) : illusion plus forte et persistante (prior plus important)
pppd <- tibble(
  delay = delays,
  mean  = c(2.40, 2.32, 2.23, 2.14, 2.05, 1.95, 1.85),
  sd    = c(1.00, 1.05, 1.10, 1.10, 1.15, 1.20, 1.20),
  n     = 20
)


groups <- list("Controls" = controls, "Other patients" = other_patients, "PPPD" = pppd)

# ---- 2. Réglages ------------------------------------------------------------

group_colors <- setNames(c("turquoise4", "mediumpurple4", "magenta4" ), names(groups))

show_error   <- TRUE          # barres d'erreur
err_type     <- "se"          # "se" = erreur standard (sd/sqrt(n)) ; "sd" = écart type
y_lim        <- c(0, 3)       # limites de l'axe y
y_breaks     <- 0:3           # graduations
unit_label   <- " ms"         # suffixe des délais ("" pour aucun)
offset_step  <- 0.06          # décalage horizontal entre groupes (0 = superposés)
y_label      <- "Self location drift"

# ---- 3. Mise en forme -------------------------------------------------------

offsets <- setNames(
  (seq_along(groups) - mean(seq_along(groups))) * offset_step,
  names(groups)
)

df <- bind_rows(groups, .id = "group") %>%
  dplyr::mutate(
    group = factor(group, levels = names(groups)),
    err   = if (err_type == "sd") sd else sd / sqrt(n),
    x     = match(delay, delays) + unname(offsets[as.character(group)])
  )

# ---- 4. Graphique -----------------------------------------------------------

drift_plot <- ggplot(df, aes(x = x, y = mean, colour = group, group = group)) +
  geom_line(linewidth = 0.6, alpha = 0.8) +
  { if (show_error)
    geom_errorbar(aes(ymin = mean - err, ymax = mean + err),
                  width = 0.12, linewidth = 0.7) } +
  geom_point(size = 3.5) +
  scale_colour_manual(values = group_colors, name = NULL) +
  scale_x_continuous(breaks = seq_along(delays),
                     labels = paste0(delays, unit_label),
                     expand = expansion(add = 0.5)) +
  scale_y_continuous(limits = y_lim, breaks = y_breaks,
                     expand = expansion(mult = 0.04)) +
  labs(x = "Asynchrony delay (ms)", y = y_label) +
  theme_minimal(base_size = 14) +
  theme(
    panel.grid      = element_blank(),
    axis.line       = element_line(colour = "black", linewidth = 0.2),
    axis.ticks      = element_line(colour = "black"),
    axis.text       = element_text(colour = "black", size = 17),
    axis.title      = element_text(size = 17),
    legend.position = "top",
    legend.text     = element_text(size = 15)
  )

drift_plot

# ---- 5. Sauvegarde ----------------------------------------------------------
ggsave(
  path = here::here("FBI_Pilote", "figures"),
  filename = "simulated_drift_curve2.png",
  plot     = drift_plot,
  width    = 9,
  height   = 5.5,
  dpi      = 300
)





#############################################################################################################
#Illustration Bayesian Causal Inference Theory #
#############################################################################################################
library(ggplot2)

# Définition des paramètres sur l'échelle log(RR)
# 1. Prior (rouge)
mean_prior <- log(1.5)
sd_prior <- 0.25

# 2. Likelihood / Data (vert)
mean_like <- log(0.45)
sd_like <- 0.50

# 3. Posterior (bleu)
# Précision = 1/var. La précision postérieure est la somme des précisions.
prec_prior <- 1 / (sd_prior^2)
prec_like <- 1 / (sd_like^2)
prec_post <- prec_prior + prec_like

sd_post <- sqrt(1 / prec_post)
mean_post <- (mean_prior * prec_prior + mean_like * prec_like) / prec_post

# Création de la grille de valeurs pour le risque relatif (RR)
rr_seq <- seq(0.15, 3.5, length.out = 1000)
x_log <- log(rr_seq)

df <- data.frame(
  rr = rr_seq,
  prior = dnorm(x_log, mean = mean_prior, sd = sd_prior),
  like  = dnorm(x_log, mean = mean_like, sd = sd_like),
  post  = dnorm(x_log, mean = mean_post, sd = sd_post)
)

# Construction du graphique[cite: 1]
ggplot(df, aes(x = rr)) +
  # 1. Surface Data / Likelihood (Vert)[cite: 1]
  geom_area(aes(y = like), fill = "chartreuse3", alpha = 0.5, color = "chartreuse4") +
  # 2. Surface Prior (Rouge)[cite: 1]
  geom_area(aes(y = prior), fill = "orchid3", alpha = 0.5, color = "orchid4") +
  # 3. Surface Posterior (Bleu)[cite: 1]
  geom_area(aes(y = post), fill = "cornflowerblue", alpha = 0.6) +
  # Contour épais pour Posterior[cite: 1]
  geom_line(aes(y = post), color = "black", linewidth = 0.8) +
  
  # Ligne verticale de référence RR = 1[cite: 1]
  geom_vline(xintercept = 1, linewidth = 0.8) +
  
  # Annotations textuelles[cite: 1]
  annotate("text", x = 0.25, y = 1.0, label = "Data or\nLikelihood", fontface = "bold", size = 6, hjust = 0.5) +
  annotate("text", x = 0.7, y = 2, label = "Posterior", fontface = "bold", size = 6, hjust = 0.5) +
  annotate("text", x = 2.2, y = 1.0, label = "Prior", fontface = "bold", size = 6, hjust = 0) +
  
  # Configuration des axes et de l'échelle log[cite: 1]
  scale_x_log10(breaks = c(0.2, 0.4, 1, 3), labels = c("0.2", "0.4", "1", "3")) +
  labs(x = "Relative Risk (log scale)", y = NULL) +
  
  # Personnalisation du thème pour un rendu épuré[cite: 1]
  theme_classic() +
  theme(
    axis.line.y = element_blank(),
    axis.text.y = element_blank(),
    axis.ticks.y = element_blank(),
    axis.title.x = element_text(size=17, face = "bold"),
    axis.text.x = element_text(size = 17),
    axis.line.x = element_line(linewidth = 0.2)
  )

ggsave(
  path = here::here("FBI_Pilote", "figures"),
  filename = "BCI_illustration.png",
  plot     = drift_plot,
  width    = 9,
  height   = 5.5,
  dpi      = 300
)

