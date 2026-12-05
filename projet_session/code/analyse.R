# POL-6078 : Analyse et visualisation - Système électoral et représentation des femmes
# Auteure : Léanne Archambault

library(tidyverse)
library(readxl)
library(knitr)

# 1. Importation et nettoyage des données QoG
donnees <- read_excel(here::here("projet_session", "data", "qog_bas_cs.xlsx"))

df_clean <- donnees %>%
  select(cname, femmes_pct = ipu_l_sw, systeme = gol_est) %>%
  drop_na(femmes_pct, systeme) %>%
  mutate(
    systeme_label = case_when(
      systeme == 1 ~ "Majoritaire",
      systeme == 2 ~ "Proportionnel",
      systeme == 3 ~ "Mixte",
      TRUE ~ "Autre"
    )
  ) %>%
  filter(systeme_label %in% c("Majoritaire", "Proportionnel", "Mixte"))

# 2. Tableau des statistiques descriptives
tableau_stats <- df_clean %>%
  group_by(systeme_label) %>%
  summarise(
    `Nombre de pays (N)` = n(),
    `Moyenne (%)` = round(mean(femmes_pct), 1),
    `Médiane (%)` = round(median(femmes_pct), 1),
    `Écart-type` = round(sd(femmes_pct), 1)
  ) %>%
  rename(`Système électoral` = systeme_label)

# 3. Test statistique (t-test entre Proportionnel et Majoritaire)
test_t <- t.test(
  femmes_pct ~ systeme_label,
  data = filter(df_clean, systeme_label %in% c("Majoritaire", "Proportionnel"))
)

# 4. Calcul des moyennes et intervalles de confiance à 95 % par système
df_bandes <- df_clean %>%
  group_by(systeme_label) %>%
  summarise(
    n = n(),
    moyenne = mean(femmes_pct),
    se = sd(femmes_pct) / sqrt(n),
    ic_bas = moyenne - 1.96 * se,
    ic_haut = moyenne + 1.96 * se
  )

# 5. Création du graphique à bandes
graphique_systemes <- ggplot(
  df_bandes,
  aes(x = reorder(systeme_label, moyenne), y = moyenne, fill = systeme_label)
) +
  geom_col(width = 0.55, alpha = 0.85, color = "gray20") +
  geom_errorbar(
    aes(ymin = ic_bas, ymax = ic_haut),
    width = 0.14, linewidth = 0.6, color = "gray25"
  ) +
  geom_text(
    aes(label = paste0(round(moyenne, 1), " %"), y = ic_haut + 2.2),
    fontface = "bold", size = 3.8, color = "gray15"
  ) +
  scale_fill_manual(values = c(
    "Majoritaire" = "#c92200",
    "Mixte" = "#CB2027",
    "Proportionnel" = "#8B0000"
  )) +
  labs(
    title = "Part moyenne des femmes au parlement\nselon le système électoral",
    x = "Type de système électoral",
    y = "Femmes à la chambre basse (%)"
  ) +
  scale_y_continuous(limits = c(0, 42), breaks = seq(0, 40, by = 10)) +
  theme_classic(base_size = 11) +
  theme(
    legend.position = "none",
    plot.title = element_text(face = "bold", size = 11.5, hjust = 0.5),
    axis.title = element_text(face = "bold"),
    panel.grid.major.y = element_line(color = "gray90", linewidth = 0.4)
  )

# 6. Exportation du graphique dans le dossier images/
#dir.create("images", showWarnings = FALSE)
#ggsave(
  #filename = "projet_session/images/graphique_systemes.png",
  #plot = graphique_systemes,
  #width = 7,
  #height = 4.5,
  #dpi = 300
#)
