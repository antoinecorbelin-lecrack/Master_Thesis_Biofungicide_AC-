# Feature of plantbact 


library(tidyverse)

limma <- read.csv("C:/Users/antoi/OneDrive - Université de Lausanne/Bureau/Travail de master/final experiment/resultfinalexp (1)/result/treatmentx_bact/figures/limma/files/limma_pairwise_long.csv")

# Seuil exact du dashboard
sig <- limma %>%
  filter(p_value < 0.05, abs(logFC) >= 1) %>%
  mutate(direction = ifelse(logFC > 0, "UP", "DOWN"))

# 1. Résumé total UP et DOWN
sig %>%
  group_by(contrast, direction) %>%
  summarise(n = n(), .groups = "drop") %>%
  pivot_wider(names_from = direction,
              values_from = n,
              values_fill = 0) %>%
  mutate(total = UP + DOWN)

# 2. Classes chimiques impactées UP + DOWN ensemble
sig %>%
  filter(npc_superclass != "Unclassified") %>%
  group_by(contrast, npc_superclass) %>%
  summarise(
    n_total = n(),
    n_up = sum(direction == "UP"),
    n_down = sum(direction == "DOWN"),
    .groups = "drop"
  ) %>%
  arrange(contrast, desc(n_total)) %>%
  group_by(contrast) %>%
  slice_max(n_total, n = 8)


# Feature of plantbenefical 


library(tidyverse)

limma <- read.csv("C:/Users/antoi/OneDrive - Université de Lausanne/Bureau/Travail de master/final experiment/resultfinalexp (1)/result/treatmentx_ben/figures/limma/files/limma_pairwise_long.csv")

# Seuil exact du dashboard
sig <- limma %>%
  filter(p_value < 0.05, abs(logFC) >= 1) %>%
  mutate(direction = ifelse(logFC > 0, "UP", "DOWN"))

# 1. Résumé total UP et DOWN
sig %>%
  group_by(contrast, direction) %>%
  summarise(n = n(), .groups = "drop") %>%
  pivot_wider(names_from = direction,
              values_from = n,
              values_fill = 0) %>%
  mutate(total = UP + DOWN)

# 2. Classes chimiques impactées UP + DOWN ensemble
sig %>%
  filter(npc_superclass != "Unclassified") %>%
  group_by(contrast, npc_superclass) %>%
  summarise(
    n_total = n(),
    n_up = sum(direction == "UP"),
    n_down = sum(direction == "DOWN"),
    .groups = "drop"
  ) %>%
  arrange(contrast, desc(n_total)) %>%
  group_by(contrast) %>%
  slice_max(n_total, n = 8)





## Feature of plantconsortium

library(tidyverse)

limma <- read.csv("C:/Users/antoi/OneDrive - Université de Lausanne/Bureau/Travail de master/final experiment/resultfinalexp (1)/result/treatmentx_con/figures/limma/files/limma_pairwise_long.csv")

# Seuil exact du dashboard
sig <- limma %>%
  filter(p_value < 0.05, abs(logFC) >= 1) %>%
  mutate(direction = ifelse(logFC > 0, "UP", "DOWN"))

# 1. Résumé total UP et DOWN
sig %>%
  group_by(contrast, direction) %>%
  summarise(n = n(), .groups = "drop") %>%
  pivot_wider(names_from = direction,
              values_from = n,
              values_fill = 0) %>%
  mutate(total = UP + DOWN)

# 2. Classes chimiques impactées UP + DOWN ensemble
sig %>%
  filter(npc_superclass != "Unclassified") %>%
  group_by(contrast, npc_superclass) %>%
  summarise(
    n_total = n(),
    n_up = sum(direction == "UP"),
    n_down = sum(direction == "DOWN"),
    .groups = "drop"
  ) %>%
  arrange(contrast, desc(n_total)) %>%
  group_by(contrast) %>%
  slice_max(n_total, n = 8)



## Feature for pathogen 


library(tidyverse)

limma <- read.csv("C:/Users/antoi/OneDrive - Université de Lausanne/Bureau/Travail de master/final experiment/resultfinalexp (1)/result/treatmentx_pat/figures/limma/files/limma_pairwise_long.csv")

# Seuil exact du dashboard
sig <- limma %>%
  filter(p_value < 0.05, abs(logFC) >= 1) %>%
  mutate(direction = ifelse(logFC > 0, "UP", "DOWN"))

# 1. Résumé total UP et DOWN
sig %>%
  group_by(contrast, direction) %>%
  summarise(n = n(), .groups = "drop") %>%
  pivot_wider(names_from = direction,
              values_from = n,
              values_fill = 0) %>%
  mutate(total = UP + DOWN)

# 2. Classes chimiques impactées UP + DOWN ensemble
sig %>%
  filter(npc_superclass != "Unclassified") %>%
  group_by(contrast, npc_superclass) %>%
  summarise(
    n_total = n(),
    n_up = sum(direction == "UP"),
    n_down = sum(direction == "DOWN"),
    .groups = "drop"
  ) %>%
  arrange(contrast, desc(n_total)) %>%
  group_by(contrast) %>%
  slice_max(n_total, n = 8)




## confrontation 

library(tidyverse)

limma <- read.csv("C:/Users/antoi/OneDrive - Université de Lausanne/Bureau/Travail de master/Confrontation test/condition1/figures/limma/files/limma_pairwise_long.csv")

# Confrontation vs beneficial
sig_conf_vs_ben <- limma %>%
  filter(contrast == "confrontation_vs_beneficial",
         p_value < 0.05, abs(logFC) >= 1) %>%
  mutate(direction = ifelse(logFC > 0, "UP", "DOWN"))

sig_conf_vs_ben %>%
  group_by(direction) %>%
  summarise(n = n(), .groups = "drop") %>%
  pivot_wider(names_from = direction,
              values_from = n,
              values_fill = 0) %>%
  mutate(total = UP + DOWN)

# Classes chimiques UP et DOWN pour confrontation_vs_beneficial
sig %>%
  filter(contrast == "confrontation_vs_beneficial",
         npc_superclass != "Unclassified") %>%
  group_by(npc_superclass) %>%
  summarise(
    n_total = n(),
    n_up = sum(direction == "UP"),
    n_down = sum(direction == "DOWN"),
    .groups = "drop"
  ) %>%
  arrange(desc(n_total)) %>%
  slice_max(n_total, n = 8)

# Confrontation vs pathogen
# Note: on inverse UP/DOWN pour tout ramener du point de vue de la confrontation
sig_conf_vs_path <- limma %>%
  filter(contrast == "pathogen_vs_confrontation",
         p_value < 0.05, abs(logFC) >= 1) %>%
  mutate(direction = ifelse(logFC > 0, "DOWN", "UP"))

sig_conf_vs_path %>%
  group_by(direction) %>%
  summarise(n = n(), .groups = "drop") %>%
  pivot_wider(names_from = direction,
              values_from = n,
              values_fill = 0) %>%
  mutate(total = UP + DOWN)




# Classes chimiques UP et DOWN pour pathogen_vs_confrontation
sig %>%
  filter(contrast == "pathogen_vs_confrontation",
         npc_superclass != "Unclassified") %>%
  group_by(npc_superclass) %>%
  summarise(
    n_total = n(),
    n_up = sum(direction == "UP"),
    n_down = sum(direction == "DOWN"),
    .groups = "drop"
  ) %>%
  arrange(desc(n_total)) %>%
  slice_max(n_total, n = 8)



library(tidyverse)
library(ggplot2)

conf_vs_ben <- sig %>%
  filter(contrast == "confrontation_vs_beneficial",
         npc_superclass != "Unclassified") %>%
  group_by(npc_superclass) %>%
  summarise(
    UP_CvB = sum(direction == "UP"),
    DOWN_CvB = sum(direction == "DOWN"),
    total_CvB = n(),
    .groups = "drop"
  )

conf_vs_path <- limma %>%
  filter(contrast == "pathogen_vs_confrontation",
         p_value < 0.05, abs(logFC) >= 1,
         npc_superclass != "Unclassified") %>%
  mutate(direction_conf = ifelse(logFC > 0, "DOWN", "UP")) %>%
  group_by(npc_superclass) %>%
  summarise(
    UP_CvP = sum(direction_conf == "UP"),
    DOWN_CvP = sum(direction_conf == "DOWN"),
    total_CvP = n(),
    .groups = "drop"
  )

combined <- full_join(conf_vs_ben, conf_vs_path, by = "npc_superclass") %>%
  replace_na(list(UP_CvB = 0, DOWN_CvB = 0, total_CvB = 0,
                  UP_CvP = 0, DOWN_CvP = 0, total_CvP = 0))

top10_all <- combined %>%
  mutate(total_combined = total_CvB + total_CvP) %>%
  slice_max(total_combined, n = 10) %>%
  pull(npc_superclass)

combined_filtered <- combined %>%
  filter(npc_superclass %in% top10_all)


long <- combined_filtered %>%
  pivot_longer(cols = c(UP_CvB, DOWN_CvB, UP_CvP, DOWN_CvP),
               names_to = "condition",
               values_to = "n") %>%
  mutate(
    direction = ifelse(str_detect(condition, "UP"), "UP", "DOWN"),
    contrast = ifelse(str_detect(condition, "CvB"),
                      "Confrontation vs C. rosea",
                      "Confrontation vs R. solani"),
    n_signed = ifelse(direction == "UP", n, -n),
    label = ifelse(n > 0, as.character(n), ""),
    label_pos = ifelse(direction == "UP", n_signed + 0.8, n_signed - 0.8)
  )

colors <- c("UP" = "#639922", "DOWN" = "#D85A30")

ggplot(long, aes(x = reorder(npc_superclass, n_signed),
                 y = n_signed,
                 fill = direction)) +
  geom_bar(stat = "identity", position = "stack", width = 0.7) +
  geom_text(aes(y = label_pos, label = label),
            hjust = ifelse(long$direction == "UP", -0.1, 1.1),
            size = 3,
            color = "grey30") +
  geom_hline(yintercept = 0, linewidth = 0.4, color = "grey40") +
  facet_wrap(~contrast, ncol = 2) +
  coord_flip() +
  scale_fill_manual(values = colors,
                    labels = c("DOWN" = "DOWN in confrontation",
                               "UP" = "UP in confrontation")) +
  scale_y_continuous(labels = abs,
                     expand = expansion(mult = c(0.15, 0.15))) +
  labs(x = NULL,
       y = "Number of significant features",
       fill = NULL) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "bottom",
    strip.text = element_text(face = "italic", size = 11),
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank(),
    axis.text.y = element_text(size = 10)
  )


## only in confrontation 


only_confrontation <- limma %>%
  filter(contrast %in% c("confrontation_vs_beneficial",
                         "pathogen_vs_confrontation")) %>%
  group_by(Feature) %>%
  summarise(
    up_vs_ben = any(contrast == "confrontation_vs_beneficial" & 
                      logFC > 1 & p_value < 0.05),
    up_vs_path = any(contrast == "pathogen_vs_confrontation" & 
                       logFC < -1 & p_value < 0.05),
    class = first(npc_superclass),
    .groups = "drop"
  ) %>%
  filter(up_vs_ben == TRUE & up_vs_path == TRUE)

cat("Total features exclusives à la confrontation:", nrow(only_confrontation), "\n\n")

top10_exclusive <- only_confrontation %>%
  filter(class != "Unclassified") %>%
  count(class, name = "n_features") %>%
  arrange(desc(n_features)) %>%
  slice_max(n_features, n =5)

print(top10_exclusive)

 ggplot(top10_exclusive, 
       aes(x = reorder(class, n_features), y = n_features)) +
  geom_bar(stat = "identity", fill = "#1D9E75", width = 0.7) +
  geom_text(aes(label = n_features),
            hjust = -0.2,
            size = 3.5,
            color = "grey30") +
  coord_flip() +
  scale_y_continuous(expand = expansion(mult = c(0, 0.2))) +
  labs(x = NULL,
       y = "Number of features exclusive to confrontation",
       title = "Chemical classes of features exclusively 
       detected in confrontation") +
  theme_minimal(base_size = 12) +
  theme(
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank(),
    axis.text.y = element_text(size = 10),
    plot.title = element_text(size = 12, face = "plain")
  )
 
 
 # Features UP dans les deux contrastes simultanément
 up_both <- limma %>%
   filter(contrast %in% c("confrontation_vs_beneficial",
                          "pathogen_vs_confrontation"),
          p_value < 0.05, abs(logFC) >= 1) %>%
   mutate(direction_conf = case_when(
     contrast == "confrontation_vs_beneficial" & logFC > 0 ~ "UP",
     contrast == "pathogen_vs_confrontation" & logFC < 0 ~ "UP",
     TRUE ~ "OTHER"
   )) %>%
   filter(direction_conf == "UP") %>%
   group_by(Feature) %>%
   summarise(
     n_contrasts = n(),
     class = first(npc_superclass),
     mean_logFC = mean(abs(logFC)),
     .groups = "drop"
   ) %>%
   filter(n_contrasts == 2)
 
 cat("Total features UP dans les deux contrastes:", nrow(up_both), "\n\n")
 
 # Résumé par classe chimique
 up_both_classes <- up_both %>%
   filter(class != "Unclassified") %>%
   count(class, name = "n_features") %>%
   arrange(desc(n_features)) %>%
   slice_max(n_features, n = 10)
 
 print(up_both_classes)
 
 # Barplot
 ggplot(up_both_classes,
        aes(x = reorder(class, n_features), y = n_features)) +
   geom_bar(stat = "identity", fill = "#1D9E75", width = 0.7) +
   geom_text(aes(label = n_features),
             hjust = -0.2,
             size = 3.5,
             color = "grey30") +
   coord_flip() +
   scale_y_continuous(expand = expansion(mult = c(0, 0.2))) +
   labs(x = NULL,
        y = "Number of features UP in both contrasts",
        title = "Chemical classes enriched in confrontation vs both monocultures") +
   theme_minimal(base_size = 12) +
   theme(
     panel.grid.major.y = element_blank(),
     panel.grid.minor = element_blank(),
     axis.text.y = element_text(size = 10),
     plot.title = element_text(size = 11, face = "plain")
   )

 
 
 ## Final experiment biocontrol in infectious contexte
 limma <- read.csv("C:/Users/antoi/OneDrive - Université de Lausanne/Bureau/Travail de master/final experiment/treatmentx/figures/limma/files/limma_pairwise_long.csv")
 
 # Ctrl vs pathogen
 # Note: on inverse UP/DOWN pour tout ramener du point de vue de la confrontation
 sig_conf_vs_path <- limma %>%
   filter(contrast == "plantpathogen_vs_plant_contr",
          p_value < 0.05, abs(logFC) >= 1) %>%
   mutate(direction = ifelse(logFC > 0, "DOWN", "UP"))
 
 sig_conf_vs_path %>%
   group_by(direction) %>%
   summarise(n = n(), .groups = "drop") %>%
   pivot_wider(names_from = direction,
               values_from = n,
               values_fill = 0) %>%
   mutate(total = UP + DOWN)
 
 
 
 
 # Classes chimiques UP et DOWN pour pathogen_vs_confrontation
 sig_conf_vs_path %>%
   filter(contrast == "plantpathogen_vs_plant_contr",
          npc_superclass != "Unclassified") %>%
   group_by(npc_superclass) %>%
   summarise(
     n_total = n(),
     n_up = sum(direction == "UP"),
     n_down = sum(direction == "DOWN"),
     .groups = "drop"
   ) %>%
   arrange(desc(n_total)) %>%
   slice_max(n_total, n = 8)
##  We can also automatised the question with a loop

 library(tidyverse)
 
 ## Final experiment biocontrol in infectious context
 limma <- read.csv("C:/Users/antoi/OneDrive - Université de Lausanne/Bureau/Travail de master/final experiment/treatmentx/figures/limma/files/limma_pairwise_long.csv")
 
 # Fonction pour extraire les stats d'un contraste
 get_stats <- function(contrast_name, invert = FALSE) {
   df <- limma %>%
     filter(contrast == contrast_name,
            p_value < 0.05, abs(logFC) >= 1) %>%
     mutate(direction = ifelse(logFC > 0, "UP", "DOWN"))
   if (invert) {
     df <- df %>%
       mutate(direction = ifelse(direction == "UP", "DOWN", "UP"))
   }
   return(df)
 }
 
 # Fonction pour obtenir les classes chimiques
 get_classes <- function(df) {
   df %>%
     filter(npc_superclass != "Unclassified") %>%
     group_by(npc_superclass) %>%
     summarise(
       n_total = n(),
       n_up = sum(direction == "UP"),
       n_down = sum(direction == "DOWN"),
       .groups = "drop"
     ) %>%
     arrange(desc(n_total)) %>%
     slice_max(n_total, n = 8)
 }
 
 # Fonction pour obtenir le résumé UP/DOWN
 get_summary <- function(df, label) {
   df %>%
     group_by(direction) %>%
     summarise(n = n(), .groups = "drop") %>%
     pivot_wider(names_from = direction,
                 values_from = n,
                 values_fill = 0) %>%
     mutate(total = UP + DOWN,
            contrast = label)
 }
 
 # Afficher résumé + classes pour un contraste
 show_contrast <- function(contrast_name, label, invert = FALSE) {
   cat("\n================================================\n")
   cat(paste("===", label, "===\n"))
   cat("================================================\n")
   df <- get_stats(contrast_name, invert)
   if (nrow(df) == 0) {
     cat("Aucune feature significative trouvée\n")
     return()
   }
   cat("\nRésumé UP/DOWN:\n")
   print(get_summary(df, label))
   cat("\nClasses chimiques:\n")
   print(get_classes(df))
 }
 
 # === COMPARAISONS VS CONTROLE ===
 show_contrast("plantpathogen_vs_plant_contr", 
               "pathogen vs control")
 
 show_contrast("plantfungiconfrontation_vs_plant_contr", 
               "fungiconfrontation vs control")
 
 show_contrast("plant_contr_vs_all", 
               "all vs control", 
               invert = TRUE)  # Inversé car contr_vs_all
 
 # === COMPARAISONS ENTRE INFECTES ===
 show_contrast("plantpathogen_vs_plantfungiconfrontation", 
               "pathogen vs fungiconfrontation")
 
 show_contrast("plantpathogen_vs_all", 
               "pathogen vs all")
 
 show_contrast("plantfungiconfrontation_vs_all", 
               "fungiconfrontation vs all")
 
 # We can then do a graph that compare the main differences class between infected plant 
 
 # Top 10 indépendant par comparaison  --> méthode utilisé 
 top10_FvP <- path_vs_fungi %>%
   mutate(total = UP_FvP + DOWN_FvP) %>%
   slice_max(total, n = 10) %>%
   pull(npc_superclass)
 
 top10_AvP <- path_vs_all %>%
   mutate(total = UP_AvP + DOWN_AvP) %>%
   slice_max(total, n = 10) %>%
   pull(npc_superclass)
 
 top10_AvF <- fungi_vs_all %>%
   mutate(total = UP_AvF + DOWN_AvF) %>%
   slice_max(total, n = 10) %>%
   pull(npc_superclass)
 
 # Format long avec filtre par panneau
 long_FvP <- path_vs_fungi %>%
   filter(npc_superclass %in% top10_FvP) %>%
   pivot_longer(
     cols = c(UP_FvP, DOWN_FvP),
     names_to = "condition",
     values_to = "n"
   ) %>%
   mutate(
     direction = ifelse(str_detect(condition, "UP"), "UP", "DOWN"),
     contrast = "R. solani vs\nC. rosea",
     n_signed = ifelse(direction == "UP", n, -n),
     label = ifelse(n > 0, as.character(n), ""),
     label_pos = ifelse(direction == "UP", n_signed + 0.8, n_signed - 0.8)
   )
 
 long_AvP <- path_vs_all %>%
   filter(npc_superclass %in% top10_AvP) %>%
   pivot_longer(
     cols = c(UP_AvP, DOWN_AvP),
     names_to = "condition",
     values_to = "n"
   ) %>%
   mutate(
     direction = ifelse(str_detect(condition, "UP"), "UP", "DOWN"),
     contrast = "R. solani vs\nFull consortium",
     n_signed = ifelse(direction == "UP", n, -n),
     label = ifelse(n > 0, as.character(n), ""),
     label_pos = ifelse(direction == "UP", n_signed + 0.8, n_signed - 0.8)
   )
 
 long_AvF <- fungi_vs_all %>%
   filter(npc_superclass %in% top10_AvF) %>%
   pivot_longer(
     cols = c(UP_AvF, DOWN_AvF),
     names_to = "condition",
     values_to = "n"
   ) %>%
   mutate(
     direction = ifelse(str_detect(condition, "UP"), "UP", "DOWN"),
     contrast = "C. rosea vs\nFull consortium",
     n_signed = ifelse(direction == "UP", n, -n),
     label = ifelse(n > 0, as.character(n), ""),
     label_pos = ifelse(direction == "UP", n_signed + 0.8, n_signed - 0.8)
   )
 
 # Combiner les 3 datasets
 long <- bind_rows(long_FvP, long_AvP, long_AvF) %>%
   mutate(contrast = factor(contrast, levels = c(
     "R. solani vs\nC. rosea",
     "R. solani vs\nFull consortium",
     "C. rosea vs\nFull consortium"
   )))
 
 # === Figure ===
 colors <- c("UP" = "#639922", "DOWN" = "#D85A30")
 
 ggplot(long, aes(x = reorder(npc_superclass, n_signed),
                  y = n_signed,
                  fill = direction)) +
   geom_bar(stat = "identity", position = "stack", width = 0.7) +
   geom_text(aes(y = label_pos, label = label),
             hjust = ifelse(long$direction == "UP", -0.1, 1.1),
             size = 3,
             color = "grey30") +
   geom_hline(yintercept = 0, linewidth = 0.4, color = "grey40") +
   facet_wrap(~contrast, ncol = 3, scales = "free_y") +
   coord_flip() +
   scale_fill_manual(values = colors,
                     labels = c("DOWN" = "DOWN in beneficial group",
                                "UP" = "UP in beneficial group")) +
   scale_y_continuous(labels = abs,
                      expand = expansion(mult = c(0.15, 0.15))) +
   labs(x = NULL,
        y = "Number of significant features",
        fill = NULL) +
   theme_minimal(base_size = 12) +
   theme(
     legend.position = "bottom",
     strip.text = element_text(face = "italic", size = 11),
     panel.grid.major.y = element_blank(),
     panel.grid.minor = element_blank(),
     axis.text.y = element_text(size = 10)
   )