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

# Call dataset
dataset <- read.csv2("C:\\Users\\gobinet.m\\Nextcloud\\Shared\\FBI_delay\\data_pilot_delay.csv", header = TRUE, sep = ";", dec = ",", stringsAsFactors = TRUE,  na.strings = c("NA", ""))

# Filter and reorganize dataset
FBI_pilote <- dataset %>%
  filter(
    participants %in% c("P1", "P2", "P3", "P4", "P5", "P6", "P7", "P8", "P9", "P10", "P11", "P12", "P13", "P14"),
    synchrony %in% c("0", "150", "300", "450", "600", "750", "1000"),
    !is.na(selfloc)
  ) %>%
  droplevels()

colonnes_num <- c("ball_pos_x", "selfloc", "ball_pos_x.10")

FBI_pilote[colonnes_num] <- lapply(FBI_pilote[colonnes_num], function(x) {
  x <- as.character(x)          # factor → character
  x <- gsub(",", ".", x)        # virgule décimale → point
  as.numeric(x)                 # character → numeric
})


FBI_pilote$synchrony <- factor(FBI_pilote$synchrony, levels=c("0", "150", "300", "450", "600", "750", "1000"))
FBI_pilote$participants <- factor(FBI_pilote$participants, levels=c("P1", "P2", "P3", "P4", "P5", "P6", "P7", "P8", "P9", "P10", "P11", "P12", "P13", "P14"))
selfloc <- FBI_pilote$selfloc
participants <- FBI_pilote$participants
trial <- FBI_pilote$Essai
synchrony <- as.factor(FBI_pilote$synchrony)



# Descriptive stats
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


# ANOVA selfloc <- synchrony

# ANOVA Assumptions
# Normal distirbution
hist(selfloc, col="darkblue")
qqnorm(selfloc)
qqline(selfloc, col="red")
shapiro.test(selfloc)
# Homoscedasticity
bartlett.test(selfloc~synchrony)

# ANOVA
ANOVAselflocsync <- oneway.test(selfloc ~ synchrony, data=FBI_pilote, var.equal = TRUE)
ANOVAselflocsync

# Kruskal -Wallis (non parametric distribution of data)
kruskalSLsync <- kruskal.test(selfloc ~synchrony, data = FBI_pilote)
kruskalSLsync

kruskal_effsize(
  FBI_pilote,
  selfloc ~synchrony,
  ci = TRUE,
  conf.level = 0.95,
  ci.type = "perc",
  nboot = 1000
  )

dunnsSLsync <- dunn_test(selfloc ~synchrony, data = FBI_pilote, p.adjust.method="bonferroni")
print(dunnsSLsync, n=30)

dunnsSLsync <- dunn_test(selfloc ~synchrony, data = FBI_pilote, p.adjust.method="none")
print(dunnsSLsync, n=30)

dunnsSLsync <- dunn_test(selfloc ~synchrony, data = FBI_pilote, p.adjust.method="fdr")
print(dunnsSLsync, n=30)

dunnsSLsync_clean <- dunnsSLsync |>
  dplyr::select(.y., group1, group2, statistic, p, p.adj.signif)

dunnsSLsync_final <- dunnsSLsync_clean |>
  dplyr::rename(
    Variable = .y.,
    Groupe_1 = group1,
    Groupe_2 = group2,
    Z = statistic,
    p_value = p,
    Significativity = p.adj.signif
  )|>
mutate(
  Z = round(Z,3),
  p_value = round(p_value, 3)
)
  
ft <- flextable(dunnsSLsync_final)
ft <- autofit(ft)
doc <- read_docx()
doc <- body_add_flextable(doc, ft)
print(doc, target = "dunnsSLsync.docx")


    # Plot of selfloc <- sync 

    global_selfloc <- ggline(subset(FBI_pilote,!is.na(selfloc)),
           x = "synchrony",
           y = "selfloc",
           color="blue4",
           size = 1,
           point.size = 1.5,
           add = c("mean_se") # add mean and standard error
    ) +
      coord_cartesian(ylim = c(0,2)) +
      labs(y = "Self Location (mean ± SE)", x = "Asynchrony delay")+
    theme(
      axis.text = element_text(size=18),
      axis.title = element_text(size=22)
    )
    global_selfloc
    
    #Save
    path <- "C:/Users/gobinet.m/Nextcloud/Shared/FBI_delay/global_selfloc.png"
    ggsave(
      filename = path,  # chemin et nom du fichier
      plot = global_selfloc,           # le plot à sauvegarder
      width = 10,                  # largeur en pouces
      height = 8,                  # hauteur en pouces
      dpi = 300                    # résolution en dpi (300 pour publication)
    )
    
    # Plot for each individual
    ggplot(FBI_pilote, aes(x = synchrony, y = selfloc, group = participants, colour = participants)) + 
      stat_summary(fun = mean, geom = "point") + # moyenne par participant 
      stat_summary(fun.data = mean_se, geom = "errorbar", width = 0.3) + # SE 
      stat_summary(fun = mean, geom = "line") + # ligne reliant les points 
      facet_wrap(~ participants) + 
      labs(x = "Asynchrony delay", y = "Self Location (mean ± SE)") + 
      theme_minimal()+
      theme(legend.position = "none")

    
      # Presentation alternative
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
              stat_summary(fun = mean, geom = "point", size = 1.5, colour = couleurs[id]) +
              stat_summary(fun.data = mean_se, geom = "errorbar", width = 0.2, colour = couleurs[id]) +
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
        combined_plot <- wrap_plots(plots, ncol = 4)
        
        # Global axis titles
        final_plot <- combined_plot +
          plot_annotation(theme = theme(plot.margin = margin(5,5,5,5))) &
          labs(
            x = "Synchrony",
            y = "Self Location (mean ± SE)"
          )
        
        # Display
        final_plot
        
        # Save
        path <- "C:/Users/gobinet.m/Nextcloud/Shared/FBI_delay/indiv_selfloc.png"
        ggsave(
          filename = path,  # chemin et nom du fichier
          plot = final_plot,           # le plot à sauvegarder
          width = 12,                  # largeur en pouces
          height = 8,                  # hauteur en pouces
          dpi = 300                    # résolution en dpi (300 pour publication)
        )
        
  
    
    # Plot of each trial for each individual
    ggplot(subset(FBI_pilote, !is.na(selfloc) & !is.na(Essai)), aes(x = synchrony, y = selfloc, group = Essai, colour = Essai)) +
      stat_summary(fun = mean, geom = "point", size = 1) +                     # moyenne par participant
      stat_summary(fun.data = mean_se, geom = "errorbar", width = 0.1, size = 0.75) +  # SE
      stat_summary(fun = mean, geom = "line", linewidth = 0.5) +                      # ligne reliant les points
      facet_wrap(~ participants) +
      labs(x = "Asynchrony Delay", y = "Self Location (mean ± SE)", colour = "Trial") +
      theme_minimal()
    
  
    

# 2way ANOVA synchrony x ball speed
syncspeed <- aov(selfloc ~ synchrony * ball_velocity, data=FBI_pilote)
summary(syncspeed)

posthoc <- TukeyHSD(syncspeed, which = "synchrony:ball_velocity")
posthoc



    # Plot of selfloc <- sync x ball speed
    plot <- ggline(subset(FBI_pilote,!is.na(ball_velocity)),
           x = "synchrony",
           y = "selfloc",
           color = "ball_velocity",
           size = 1,
           point.size = 1.5,
           add = c("mean_se") # add mean and standard error
    ) +
      labs(y = "Self Location (mean ± SE)",  x = "Asynchrony delay", color = "Ball velocity")+
      coord_cartesian(ylim = c(0, 2)) +
      scale_y_continuous(breaks = seq(0, 2, by = 0.5))+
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
   
    plot
    
     # Save
    path <- "C:/Users/gobinet.m/Nextcloud/Shared/FBI_delay/global_selfloc_speed.png"
    ggsave(
      filename = path,  # chemin et nom du fichier
      plot = plot,           # le plot à sauvegarder
      width = 10,                  # largeur en pouces
      height = 8,                  # hauteur en pouces
      dpi = 300                    # résolution en dpi (300 pour publication)
    )
    
    
    
    # Other plot type
    # compute mean and standard error of the mean by subgroup
    summary_stat <- summarySE(
      subset(FBI_pilote, !is.na(ball_velocity) & !is.na(selfloc)),
      measurevar = "selfloc",
      groupvars = c("synchrony", "ball_velocity")
    )
    
    # plot mean and standard error of the mean
    ggplot(
      summary_stat, 
      aes(x = synchrony, y = selfloc, colour = ball_velocity)
    ) +
      geom_errorbar(aes(ymin = selfloc - se, ymax = selfloc + se), # add error bars
                    width = 0.1 # width of error bars
      ) +
      geom_point() +
      labs(y = "Self Location")
    
    
  # Plot for each individual
    ggplot(subset(FBI_pilote, !is.na(selfloc)), aes(x = synchrony, y = selfloc, group = ball_velocity, colour = ball_velocity)) +
      stat_summary(fun = mean, geom = "point") +                     # moyenne par participant
      stat_summary(fun.data = mean_se, geom = "errorbar", width = 0.3) +  # SE
      stat_summary(fun = mean, geom = "line") +                      # ligne reliant les points
      facet_wrap(~ participants) +
      labs(x = "Asynchrony delay", y = "Self Location (mean ± SE)", color = "Ball velocity") +
      theme_minimal()
            
            # Alternative presentation
            # Create one graph per participant
            plots <- participants %>%
              set_names() %>%
              map(function(id) {
                ggplot(FBI_pilote %>% filter(participants == id),
                       aes(x = synchrony, y = selfloc, group = ball_velocity, colour = ball_velocity)) +
                  stat_summary(fun = mean, geom = "point", size = 1.5) +
                  stat_summary(fun.data = mean_se, geom = "errorbar", width = 0.2) +
                  stat_summary(fun = mean, geom = "line", linewidth = 0.5) +
                  scale_x_discrete(expand = c(0.05, 0.05)) + 
                  labs(title = id) +
                  theme_classic() +
                  theme(
                    # supprimer la légende sur tous les plots sauf le premier
                    legend.position = ifelse(id == participants[1], "right", "none"),
                    axis.line = element_line(color="grey35",linewidth=0.5),
                    axis.title.x = element_blank(),
                    axis.title.y = element_blank(),
                    axis.text.x = element_text(size = 8),
                    axis.text.y = element_text(size = 8),
                    plot.title = element_text(size = 10, hjust = 0.5)
                  )
              })
            
            # Plot y limits
            y_limits <- c(-1.5, 3.5)
            plots <- map(plots, ~ .x + coord_cartesian(ylim = y_limits) +
                           theme(axis.text.x = element_text(size = 10),
                                 axis.text.y = element_text(size = 10)))
            
            # Combine plots
            combined_plot <- wrap_plots(plots, ncol = 4, guides = "collect")
            
            # Global titles
            final_plot <- combined_plot +
              plot_annotation(theme = theme(plot.margin = margin(5,5,5,5))) &
              labs(
                x = "Synchrony",
                y = "Self Location (mean ± SE)",
                color = "Ball velocity"
              )
            
            # Display
            final_plot
            
            # Définir le chemin complet du fichier
            path <- "C:/Users/gobinet.m/Nextcloud/Shared/FBI_delay/indiv_selfloc_speed.png"
            
            # Sauvegarder le plot
            ggsave(
              filename = path,  # chemin et nom du fichier
              plot = final_plot,           # le plot à sauvegarder
              width = 10,                  # largeur en pouces
              height = 8,                  # hauteur en pouces
              dpi = 300                    # résolution en dpi (300 pour publication)
            )
            
    
    # Plot of each trial for each individual
    ggplot(subset(FBI_pilote, !is.na(selfloc) & !is.na(Essai)), 
           aes(x = synchrony, y = selfloc, colour = ball_velocity, group = interaction(Essai, ball_velocity))) +
      geom_line(size = 0.5, alpha = 0.8) +  # une ligne par essai × vitesse
      geom_point(size = 1) +
      facet_wrap(~ participants) +
      labs(
        x = "Aynchrony delay",
        y = "Self Location (mean ± SE)",
        colour = "Ball Velocity"
      ) +
      theme_minimal()
    
    
    
    
# z scores transformation per speed
  FBI_pilote_z <- subset(FBI_pilote, !is.na(selfloc))
    
  # Normalization per individual
  FBI_pilote_z$selfloc_z <- with(FBI_pilote_z, ave(selfloc, participants, ball_velocity, FUN = scale))
 
  # Plot for each individual
  ggplot(subset(FBI_pilote_z, !is.na(selfloc_z)), aes(x = synchrony, y = selfloc_z, group = ball_velocity, colour = ball_velocity)) +
    stat_summary(fun = mean, geom = "point") +                     # moyenne par participant
    stat_summary(fun.data = mean_se, geom = "errorbar", width = 0.3) +  # SE
    stat_summary(fun = mean, geom = "line") +                      # ligne reliant les points
    facet_wrap(~ participants) +
    labs(x = "Synchrony", y = "Self Location (mean ± SE)") +
    theme_minimal()
  
# ANOVA
ANOVAselflocsync <- oneway.test(selfloc_z ~ synchrony, data=FBI_pilote_z, var.equal = TRUE)
ANOVAselflocsync

# Kruskal -Wallis (non parametric distribution of data)
kruskalSLsync <- kruskal.test(selfloc_z ~synchrony, data = FBI_pilote_z)
kruskalSLsync

kruskal_effsize(
  FBI_pilote_z,
  selfloc_z ~synchrony,
  ci = TRUE,
  conf.level = 0.95,
  ci.type = "perc",
  nboot = 1000
)

dunnsSLsyncZ <- dunn_test(selfloc_z ~synchrony, data = FBI_pilote_z, p.adjust.method="bonferroni")
print(dunnsSLsyncZ, n=30)

dunnsSLsyncZ <- dunn_test(selfloc_z ~synchrony, data = FBI_pilote_z, p.adjust.method="none")
print(dunnsSLsyncZ, n=30)

dunnsSLsyncZ <- dunn_test(selfloc_z ~synchrony, data = FBI_pilote_z, p.adjust.method="fdr")
print(dunnsSLsyncZ, n=30)

##### Export dunn resutls into word table ######
dunnsSLsyncZ_clean <- dunnsSLsyncZ |>
  dplyr::select(.y., group1, group2, statistic, p.adj, p.adj.signif)

dunnsSLsyncZ_final <- dunnsSLsyncZ_clean |>
  dplyr::rename(
    Variable = .y.,
    Groupe_1 = group1,
    Groupe_2 = group2,
    Z = statistic,
    p_value = p.adj,
    Significativity = p.adj.signif
  )|>
  mutate(
    Z = round(Z,3),
    p_value = round(p_value, 3)
  )

ft <- flextable(dunnsSLsyncZ_final)
ft <- autofit(ft)
doc <- read_docx()
doc <- body_add_flextable(doc, ft)
print(doc, target = "dunnsSLsyncZ.docx")


  # Plot of selfloc_z <- sync 
  ggline(FBI_pilote_z,
         x = "synchrony",
         y = "selfloc_z",
         color="cyan3",
         size = 1,
         point.size = 1.5,
         add = c("mean_se") # add mean and standard error
  ) +
    labs(y = "Z transformed Self Location (mean ± SE)",  x = "Aynchrony delay")+
    theme(
      axis.text = element_text(size=18),
      axis.title = element_text(size=22)
    )

  
  

  # Plot of selfloc_z <- sync x ball speed
  plot <- ggline(subset(FBI_pilote_z,!is.na(ball_velocity)),
                 x = "synchrony",
                 y = "selfloc_z",
                 color = "ball_velocity",
                 size = 1,
                 point.size = 1.5,
                 add = c("mean_se") # add mean and standard error
  ) +
    labs(y = "Z transformed Self Location (mean ± SE)",  x = "Asynchrony delay", color = "Ball velocity")+
    coord_cartesian(ylim = c(-0.6, 0.6)) +
    scale_y_continuous(breaks = seq(-0.6, 0.6, by = 0.1), labels=comma)+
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
  
  plot
  
  

########## Questionnaires analysis ##########
  
  # Filter and reorganize dataset
  FBI_pilote_Q <- dataset %>%
    filter(
      participants %in% c("P1", "P2", "P3", "P4", "P5", "P6", "P7", "P8", "P9", "P10", "P11", "P12", "P13", "P14"),
      synchrony %in% c("0", "150", "300", "450", "600", "750", "1000"),
      !is.na(Q1) & !is.na(Q2) & !is.na(Q3) & !is.na(Q4)
    ) %>%
    droplevels()  
  FBI_pilote_Q$synchrony <- factor(FBI_pilote_Q$synchrony, levels=c("0", "150", "300", "450", "600", "750", "1000"))
  FBI_pilote_Q$participants <- factor(FBI_pilote_Q$participants, levels=c("P1", "P2", "P3", "P4", "P5", "P6", "P7", "P8", "P9", "P10", "P11", "P12", "P13", "P14"))
  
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

  # Descriptive stats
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
  
  
  
###### ANOVA Q1 <- synchrony ######
  
  # ANOVA Assumptions
  # Normal distirbution
  hist(Q1, col="darkblue")
  qqnorm(Q1)
  qqline(Q1, col="red")
  shapiro.test(Q1)
  # Homoscedasticity
  bartlett.test(Q1~synchrony)
  
  # ANOVA
  ANOVAselflocsync <- oneway.test(Q1 ~ synchrony, data=FBI_pilote_Q, var.equal = TRUE)
  ANOVAselflocsync
  
  # Kruskal -Wallis (non parametric distribution of data)
  kruskalSLsync <- kruskal.test(Q1 ~synchrony, data = FBI_pilote_Q)
  kruskalSLsync
  
  kruskal_effsize(
    FBI_pilote,
    Q1 ~synchrony,
    ci = TRUE,
    conf.level = 0.95,
    ci.type = "perc",
    nboot = 1000
  )
  
  dunnsSLsync <- dunn_test(Q1 ~synchrony, data = FBI_pilote_Q, p.adjust.method="bonferroni")
  print(dunnsSLsync, n=30)
  
  dunnsSLsync <- dunn_test(Q1 ~synchrony, data = FBI_pilote_Q, p.adjust.method="none")
  print(dunnsSLsync, n=30)
  
  dunnsSLsync <- dunn_test(Q1 ~synchrony, data = FBI_pilote_Q, p.adjust.method="fdr")
  print(dunnsSLsync, n=30)

  
  
###### ANOVA Q2 <- synchrony ######

# ANOVA Assumptions
# Normal distirbution
hist(Q2, col="darkblue")
qqnorm(Q2)
qqline(Q2, col="red")
shapiro.test(Q2)
# Homoscedasticity
bartlett.test(Q2~synchrony)

# ANOVA
ANOVAselflocsync <- oneway.test(Q2 ~ synchrony, data=FBI_pilote_Q, var.equal = TRUE)
ANOVAselflocsync

# Kruskal -Wallis (non parametric distribution of data)
kruskalSLsync <- kruskal.test(Q2 ~synchrony, data = FBI_pilote_Q)
kruskalSLsync

kruskal_effsize(
  FBI_pilote,
  Q2 ~synchrony,
  ci = TRUE,
  conf.level = 0.95,
  ci.type = "perc",
  nboot = 1000
)

dunnsSLsync <- dunn_test(Q2 ~synchrony, data = FBI_pilote_Q, p.adjust.method="bonferroni")
print(dunnsSLsync, n=30)

dunnsSLsync <- dunn_test(Q2 ~synchrony, data = FBI_pilote_Q, p.adjust.method="none")
print(dunnsSLsync, n=30)

dunnsSLsync <- dunn_test(Q2 ~synchrony, data = FBI_pilote_Q, p.adjust.method="fdr")
print(dunnsSLsync, n=30)  
  

###### ANOVA Q3 <- synchrony ######

# ANOVA Assumptions
# Normal distirbution
hist(Q3, col="darkblue")
qqnorm(Q3)
qqline(Q3, col="red")
shapiro.test(Q3)
# Homoscedasticity
bartlett.test(Q3~synchrony)

# ANOVA
ANOVAselflocsync <- oneway.test(Q3 ~ synchrony, data=FBI_pilote_Q, var.equal = TRUE)
ANOVAselflocsync

# Kruskal -Wallis (non parametric distribution of data)
kruskalSLsync <- kruskal.test(Q3 ~synchrony, data = FBI_pilote_Q)
kruskalSLsync

kruskal_effsize(
  FBI_pilote,
  Q3 ~synchrony,
  ci = TRUE,
  conf.level = 0.95,
  ci.type = "perc",
  nboot = 1000
)

dunnsSLsync <- dunn_test(Q3 ~synchrony, data = FBI_pilote_Q, p.adjust.method="bonferroni")
print(dunnsSLsync, n=30)

dunnsSLsync <- dunn_test(Q3 ~synchrony, data = FBI_pilote_Q, p.adjust.method="none")
print(dunnsSLsync, n=30)

dunnsSLsync <- dunn_test(Q3 ~synchrony, data = FBI_pilote_Q, p.adjust.method="fdr")
print(dunnsSLsync, n=30)



###### ANOVA Q4 <- synchrony ######

# ANOVA Assumptions
# Normal distirbution
hist(Q4, col="darkblue")
qqnorm(Q4)
qqline(Q4, col="red")
shapiro.test(Q4)
# Homoscedasticity
bartlett.test(Q4~synchrony)

# ANOVA
ANOVAselflocsync <- oneway.test(Q4 ~ synchrony, data=FBI_pilote_Q, var.equal = TRUE)
ANOVAselflocsync

# Kruskal -Wallis (non parametric distribution of data)
kruskalSLsync <- kruskal.test(Q4 ~synchrony, data = FBI_pilote_Q)
kruskalSLsync

kruskal_effsize(
  FBI_pilote,
  Q4 ~synchrony,
  ci = TRUE,
  conf.level = 0.95,
  ci.type = "perc",
  nboot = 1000
)

dunnsSLsync <- dunn_test(Q4 ~synchrony, data = FBI_pilote_Q, p.adjust.method="bonferroni")
print(dunnsSLsync, n=30)

dunnsSLsync <- dunn_test(Q4 ~synchrony, data = FBI_pilote_Q, p.adjust.method="none")
print(dunnsSLsync, n=30)

dunnsSLsync <- dunn_test(Q4 ~synchrony, data = FBI_pilote_Q, p.adjust.method="fdr")
print(dunnsSLsync, n=30)



##### Global plots of questions <- sync #####
 
### Q1 ###   
  global_Q1 <- ggline(FBI_pilote_Q,
                           x = "synchrony",
                           y = "Q1",
                           color="blue4",
                           size = 1,
                           point.size = 1.5,
                           add = c("mean_se") # add mean and standard error
  ) +
    labs(y = "Question 1", x = "Asynchrony delay")+
    theme(
      axis.text = element_text(size=18),
      axis.title = element_text(size=22)
    )
  global_Q1
  
  #Save
  path <- "C:/Users/gobinet.m/Nextcloud/Shared/FBI_delay/global_Q1.png"
  ggsave(
    filename = path,  # chemin et nom du fichier
    plot = global_Q1,           # le plot à sauvegarder
    width = 10,                  # largeur en pouces
    height = 8,                  # hauteur en pouces
    dpi = 300                    # résolution en dpi (300 pour publication)
  )
  

### Q2 ###  
  global_Q2 <- ggline(FBI_pilote_Q,
                      x = "synchrony",
                      y = "Q2",
                      color="cyan4",
                      size = 1,
                      point.size = 1.5,
                      add = c("mean_se") # add mean and standard error
  ) +
    labs(y = "Question 2", x = "Asynchrony delay")+
    theme(
      axis.text = element_text(size=18),
      axis.title = element_text(size=22)
    )
  global_Q2
  
  #Save
  path <- "C:/Users/gobinet.m/Nextcloud/Shared/FBI_delay/global_Q2.png"
  ggsave(
    filename = path,  # chemin et nom du fichier
    plot = global_Q2,           # le plot à sauvegarder
    width = 10,                  # largeur en pouces
    height = 8,                  # hauteur en pouces
    dpi = 300                    # résolution en dpi (300 pour publication)
  )


### Q3 ###  
    global_Q3 <- ggline(FBI_pilote_Q,
                      x = "synchrony",
                      y = "Q3",
                      color="green4",
                      size = 1,
                      point.size = 1.5,
                      add = c("mean_se") # add mean and standard error
  ) +
    labs(y = "Question 3", x = "Asynchrony delay")+
    theme(
      axis.text = element_text(size=18),
      axis.title = element_text(size=22)
    )
  global_Q3
  
  #Save
  path <- "C:/Users/gobinet.m/Nextcloud/Shared/FBI_delay/global_Q3.png"
  ggsave(
    filename = path,  # chemin et nom du fichier
    plot = global_Q3,           # le plot à sauvegarder
    width = 10,                  # largeur en pouces
    height = 8,                  # hauteur en pouces
    dpi = 300                    # résolution en dpi (300 pour publication)
  )
  
  

### Q4 ###  
    global_Q4 <- ggline(FBI_pilote_Q,
                      x = "synchrony",
                      y = "Q4",
                      color="darkolivegreen4",
                      size = 1,
                      point.size = 1.5,
                      add = c("mean_se") # add mean and standard error
  ) +
    labs(y = "Question 4", x = "Synchrony delay")+
    theme(
      axis.text = element_text(size=18),
      axis.title = element_text(size=22)
    )
  global_Q4
  
  #Save
  path <- "C:/Users/gobinet.m/Nextcloud/Shared/FBI_delay/global_Q4.png"
  ggsave(
    filename = path,  # chemin et nom du fichier
    plot = global_Q4,           # le plot à sauvegarder
    width = 10,                  # largeur en pouces
    height = 8,                  # hauteur en pouces
    dpi = 300                    # résolution en dpi (300 pour publication)
  )

  
  
  # Plot for each individual
  ggplot(FBI_pilote_Q, aes(x = synchrony, y = Q1, group = participants, colour = participants)) + 
    stat_summary(fun = mean, geom = "point") + # moyenne par participant 
    stat_summary(fun.data = mean_se, geom = "errorbar", width = 0.3) + # SE 
    stat_summary(fun = mean, geom = "line") + # ligne reliant les points 
    facet_wrap(~ participants) + 
    labs(x = "Synchrony", y = "Q1") + 
    theme_minimal()+
    theme(legend.position = "none")
  

##### Individual plot Q1 #####  
  #Create one graph per participant
  plots <- participants %>%
    set_names() %>%
    map(function(id) {
      ggplot(FBI_pilote_Q %>% filter(participants == id),
             aes(x = synchrony, y = Q1, group = participants, colours=participants)) +
        stat_summary(fun = mean, geom = "point", size = 1.5) +
        stat_summary(fun.data = mean_se, geom = "errorbar", width = 0.2) +
        stat_summary(fun = mean, geom = "line", linewidth = 0.5) +
        scale_x_discrete(expand = c(0.05, 0.05)) + 
        labs(title = id) +
        theme_minimal() +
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
  y_limits <- c(0, 10)
  plots <- map(plots, ~ .x + coord_cartesian(ylim = y_limits) +
                 theme(axis.text.x = element_text(size = 10), axis.text.y = element_text(size = 10)))
  
  
  # Combine graphs
  combined_plot <- wrap_plots(plots, ncol = 4)
  
  # Global axis titles
  Q1_indiv_plot <- combined_plot +
    plot_annotation(theme = theme(plot.margin = margin(5,5,5,5))) &
    labs(
      x = "Synchrony",
      y = "Self Location (mean ± SE)"
    )
  
  # Display
  Q1_indiv_plot
  
  # Save
  path <- "C:/Users/gobinet.m/Nextcloud/Shared/FBI_delay/indiv_Q1.png"
  ggsave(
    filename = path,  # chemin et nom du fichier
    plot = final_plot,           # le plot à sauvegarder
    width = 12,                  # largeur en pouces
    height = 8,                  # hauteur en pouces
    dpi = 300                    # résolution en dpi (300 pour publication)
  )
  
  
##### Individual plot Q2 #####  
  # Plot for each individual
  ggplot(FBI_pilote_Q, aes(x = synchrony, y = Q2, group = participants, colour = participants)) + 
    stat_summary(fun = mean, geom = "point") + # moyenne par participant 
    stat_summary(fun.data = mean_se, geom = "errorbar", width = 0.3) + # SE 
    stat_summary(fun = mean, geom = "line") + # ligne reliant les points 
    facet_wrap(~ participants) + 
    labs(x = "Synchrony", y = "Q2") + 
    theme_minimal()+
    theme(legend.position = "none")
  
  
  #Create one graph per participant
  plots <- participants %>%
    set_names() %>%
    map(function(id) {
      ggplot(FBI_pilote_Q %>% filter(participants == id),
             aes(x = synchrony, y = Q2, group = participants, colours=participants)) +
        stat_summary(fun = mean, geom = "point", size = 1.5) +
        stat_summary(fun.data = mean_se, geom = "errorbar", width = 0.2) +
        stat_summary(fun = mean, geom = "line", linewidth = 0.5) +
        scale_x_discrete(expand = c(0.05, 0.05)) + 
        labs(title = id) +
        theme_minimal() +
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
  y_limits <- c(0, 10)
  plots <- map(plots, ~ .x + coord_cartesian(ylim = y_limits) +
                 theme(axis.text.x = element_text(size = 10), axis.text.y = element_text(size = 10)))
  
  
  # Combine graphs
  combined_plot <- wrap_plots(plots, ncol = 4)
  
  # Global axis titles
  Q2_indiv_plot <- combined_plot +
    plot_annotation(theme = theme(plot.margin = margin(5,5,5,5))) &
    labs(
      x = "Q2",
      y = "Self Location (mean ± SE)"
    )
  
  # Display
  Q2_indiv_plot
  
  # Save
  path <- "C:/Users/gobinet.m/Nextcloud/Shared/FBI_delay/indiv_Q2.png"
  ggsave(
    filename = path,  # chemin et nom du fichier
    plot = final_plot,           # le plot à sauvegarder
    width = 12,                  # largeur en pouces
    height = 8,                  # hauteur en pouces
    dpi = 300                    # résolution en dpi (300 pour publication)
  )
  
  
  
  ##### Individual plot Q3 #####  
  # Plot for each individual
  ggplot(FBI_pilote_Q, aes(x = synchrony, y = Q3, group = participants, colour = participants)) + 
    stat_summary(fun = mean, geom = "point") + # moyenne par participant 
    stat_summary(fun.data = mean_se, geom = "errorbar", width = 0.3) + # SE 
    stat_summary(fun = mean, geom = "line") + # ligne reliant les points 
    facet_wrap(~ participants) + 
    labs(x = "Synchrony", y = "Q3") + 
    theme_minimal()+
    theme(legend.position = "none")
  
  #Create one graph per participant
  plots <- participants %>%
    set_names() %>%
    map(function(id) {
      ggplot(FBI_pilote_Q %>% filter(participants == id),
             aes(x = synchrony, y = Q3, group = participants, colours=participants)) +
        stat_summary(fun = mean, geom = "point", size = 1.5) +
        stat_summary(fun.data = mean_se, geom = "errorbar", width = 0.2) +
        stat_summary(fun = mean, geom = "line", linewidth = 0.5) +
        scale_x_discrete(expand = c(0.05, 0.05)) + 
        labs(title = id) +
        theme_minimal() +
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
  y_limits <- c(0, 10)
  plots <- map(plots, ~ .x + coord_cartesian(ylim = y_limits) +
                 theme(axis.text.x = element_text(size = 10), axis.text.y = element_text(size = 10)))
  
  
  # Combine graphs
  combined_plot <- wrap_plots(plots, ncol = 4)
  
  # Global axis titles
  Q3_indiv_plot <- combined_plot +
    plot_annotation(theme = theme(plot.margin = margin(5,5,5,5))) &
    labs(
      x = "Q3",
      y = "Self Location (mean ± SE)"
    )
  
  # Display
  Q3_indiv_plot
  
  # Save
  path <- "C:/Users/gobinet.m/Nextcloud/Shared/FBI_delay/indiv_Q3.png"
  ggsave(
    filename = path,  # chemin et nom du fichier
    plot = final_plot,           # le plot à sauvegarder
    width = 12,                  # largeur en pouces
    height = 8,                  # hauteur en pouces
    dpi = 300                    # résolution en dpi (300 pour publication)
  )
  

  
##### Individual plot Q4 #####  
  # Plot for each individual
  ggplot(FBI_pilote_Q, aes(x = synchrony, y = Q4, group = participants, colour = participants)) + 
    stat_summary(fun = mean, geom = "point") + # moyenne par participant 
    stat_summary(fun.data = mean_se, geom = "errorbar", width = 0.3) + # SE 
    stat_summary(fun = mean, geom = "line") + # ligne reliant les points 
    facet_wrap(~ participants) + 
    labs(x = "Synchrony", y = "Q4") + 
    theme_minimal()+
    theme(legend.position = "none")
  
  #Create one graph per participant
  plots <- participants %>%
    set_names() %>%
    map(function(id) {
      ggplot(FBI_pilote_Q %>% filter(participants == id),
             aes(x = synchrony, y = Q4, group = participants, colours=participants)) +
        stat_summary(fun = mean, geom = "point", size = 1.5) +
        stat_summary(fun.data = mean_se, geom = "errorbar", width = 0.2) +
        stat_summary(fun = mean, geom = "line", linewidth = 0.5) +
        scale_x_discrete(expand = c(0.05, 0.05)) + 
        labs(title = id) +
        theme_minimal() +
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
  y_limits <- c(0, 10)
  plots <- map(plots, ~ .x + coord_cartesian(ylim = y_limits) +
                 theme(axis.text.x = element_text(size = 10), axis.text.y = element_text(size = 10)))
  
  
  # Combine graphs
  combined_plot <- wrap_plots(plots, ncol = 4)
  
  # Global axis titles
  Q4_indiv_plot <- combined_plot +
    plot_annotation(theme = theme(plot.margin = margin(5,5,5,5))) &
    labs(
      x = "Q4",
      y = "Self Location (mean ± SE)"
    )
  
  # Display
  Q4_indiv_plot

  # Save
  path <- "C:/Users/gobinet.m/Nextcloud/Shared/FBI_delay/indiv_Q4.png"
  ggsave(
    filename = path,  # chemin et nom du fichier
    plot = final_plot,           # le plot à sauvegarder
    width = 12,                  # largeur en pouces
    height = 8,                  # hauteur en pouces
    dpi = 300                    # résolution en dpi (300 pour publication)
  )

  
  
############### Asynchrony detection #################### 
  
  # Filter and reorganize dataset
  FBI_pilote_2 <- dataset %>%
    filter(
      participants %in% c("P1", "P2", "P3", "P4", "P5", "P6", "P7", "P8", "P9", "P10", "P11", "P12", "P13", "P14"),
      synchrony %in% c("0_short", "150_short", "300_short", "450_short", "600_short", "750_short", "1000_short"),
      !is.na(perceptionofsynchrony)
    ) %>%
    droplevels()  
  FBI_pilote_2$synchrony <- factor(FBI_pilote_2$synchrony, 
                                   levels=c("0_short", "150_short", "300_short", "450_short", "600_short", "750_short", "1000_short"),
                                   labels = c("0", "150", "300", "450", "600", "750", "1000"))
  FBI_pilote_2$participants <- factor(FBI_pilote_2$participants, levels=c("P1", "P2", "P3", "P4", "P5", "P6", "P7", "P8", "P9", "P10", "P11", "P12", "P13", "P14"))
  FBI_pilote_2$perceptionofsynchrony <- as.numeric(as.character(FBI_pilote_2$perceptionofsynchrony))
  
  
  
  
  global_perc_sync <- ggplot(FBI_pilote_2, aes(synchrony, perceptionofsynchrony)) + 
    stat_summary(fun.y = mean, geom='bar',  fill="orchid4") +
    labs(y = "Proportion of 'synchronous' response", x = "Asynchrony delay")+
    theme_minimal()+
    theme(
      axis.text = element_text(size=14),
      axis.title = element_text(size=20))
      
  global_perc_sync
  
  
  # Plot for each individual
  
  ggplot(
    FBI_pilote_2,
    aes(x = synchrony, y = perceptionofsynchrony, fill = participants)
  ) + 
    stat_summary(fun = mean, geom = "bar") +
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