
# ============================================================
# PROJET : ETUDE DES INEGALITES DE REVENUS (1980-2025)
# Pays : Maroc, France, Allemagne, Espagne, USA
# Source : World Inequality Database (WID)
# ============================================================


# 1. INSTALLATION ET CHARGEMENT DES PACKAGES
# ============================================================

packages <- c("tidyverse", "scales")

new_packages <- packages[
  !packages %in% installed.packages()[, "Package"]
]

if (length(new_packages) > 0) {
  install.packages(new_packages)
}

library(tidyverse)
library(scales)


# 2. DEFINITION DES CHEMINS
# ============================================================

data_path <- "C:/Users/moham/Downloads/income_shares_processed"

output_path <- file.path(data_path, "results")

dir.create(output_path, showWarnings = FALSE)


# 3. IMPORTATION DES DONNEES
# ============================================================

income <- read_csv(
  file.path(data_path, "income_shares_clean.csv"),
  show_col_types = FALSE
)

quality <- read_csv(
  file.path(data_path, "income_quality_clean.csv"),
  show_col_types = FALSE
)


# 4. VERIFICATION DES DONNEES
# ============================================================

glimpse(income)

dim(income)

names(income)

summary(income)

# Nombre d'observations par pays
income %>%
  count(Country)

# Nombre d'observations par année
income %>%
  count(Year)


# 5. IDENTIFICATION DES 10 DECILES
# ============================================================

deciles <- c(
  "Q_P0P10",
  "Q_P10P20",
  "Q_P20P30",
  "Q_P30P40",
  "Q_P40P50",
  "Q_P50P60",
  "Q_P60P70",
  "Q_P70P80",
  "Q_P80P90",
  "Q_P90P100"
)

# Vérifier les colonnes disponibles
setdiff(deciles, names(income))


# 6. PREPARATION ET CONTROLE DES DONNEES
# ============================================================

income <- income %>%
  mutate(
    Year = as.integer(Year),
    across(all_of(deciles), as.numeric)
  ) %>%
  filter(
    Country %in% c(
      "Morocco",
      "France",
      "Germany",
      "Spain",
      "USA"
    ),
    Year >= 1980,
    Year <= 2025
  )

# Calcul de la somme des dix déciles
income <- income %>%
  mutate(
    total_share = rowSums(
      across(all_of(deciles)),
      na.rm = FALSE
    )
  )

# Vérifier que les parts totalisent environ 1
summary(income$total_share)

# Vérification des observations incomplètes
colSums(is.na(income))

# Vérifier les sommes différentes de 1
income %>%
  filter(abs(total_share - 1) > 0.002) %>%
  select(Country, Year, total_share)


# 7. CALCUL DU GINI A PARTIR DES DECILES
# ============================================================

# Méthode des trapèzes :
# Gini = 1 - 2 * Aire sous la courbe de Lorenz

calculate_gini <- function(shares) {

  if (any(is.na(shares))) {
    return(NA_real_)
  }

  # Parts cumulées du revenu
  cumulative_income <- c(0, cumsum(shares))

  # Parts cumulées de la population
  cumulative_population <- seq(0, 1, by = 0.1)

  # Aire sous la courbe de Lorenz
  area <- sum(
    diff(cumulative_population) *
      (
        head(cumulative_income, -1) +
          tail(cumulative_income, -1)
      ) / 2
  )

  # Coefficient de Gini
  1 - 2 * area
}


# Application du calcul à chaque pays et chaque année
gini_results <- income %>%
  rowwise() %>%
  mutate(
    Gini = calculate_gini(
      c_across(all_of(deciles))
    )
  ) %>%
  ungroup() %>%
  select(Country, Year, Gini)


# Exportation des résultats
write_csv(
  gini_results,
  file.path(data_path, "gini_by_country_year.csv")
)


# 8. CALCUL DU TOP 10% ET BOTTOM 50%
# ============================================================

income_groups <- income %>%
  mutate(
    Top10 = Q_P90P100 * 100,

    Bottom50 = (
      Q_P0P10 +
      Q_P10P20 +
      Q_P20P30 +
      Q_P30P40 +
      Q_P40P50
    ) * 100
  ) %>%
  select(
    Country,
    Year,
    Top10,
    Bottom50
  )


# 9. FUSION DES INDICATEURS
# ============================================================

results <- income_groups %>%
  left_join(
    gini_results,
    by = c("Country", "Year")
  )


# Exportation du tableau final
write_csv(
  results,
  file.path(output_path, "indicators_by_country_year.csv")
)


# 10. COMPARAISON ENTRE 1980 ET 2025
# ============================================================

comparison <- results %>%
  filter(Year %in% c(1980, 2025)) %>%
  select(
    Country,
    Year,
    Gini,
    Top10,
    Bottom50
  ) %>%
  arrange(Country, Year)

print(comparison)


# 11. MOYENNE, MINIMUM ET MAXIMUM DU GINI
# ============================================================

gini_summary <- results %>%
  group_by(Country) %>%
  summarise(
    Gini_Mean = mean(Gini, na.rm = TRUE),
    Gini_Min = min(Gini, na.rm = TRUE),
    Gini_Max = max(Gini, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(desc(Gini_Mean))

print(gini_summary)


# 12. GRAPHIQUE 1 : EVOLUTION DU GINI
# ============================================================

plot_gini <- ggplot(
  results,
  aes(
    x = Year,
    y = Gini,
    color = Country
  )
) +
  geom_line(linewidth = 1) +
  geom_point(size = 1.2) +
  labs(
    title = "Evolution de l'indice de Gini (1980-2025)",
    x = "Année",
    y = "Indice de Gini",
    color = "Pays"
  ) +
  scale_x_continuous(
    breaks = seq(1980, 2025, by = 5)
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(
      hjust = 0.5,
      face = "bold"
    )
  )

print(plot_gini)

ggsave(
  file.path(output_path, "01_gini_evolution.png"),
  plot_gini,
  width = 10,
  height = 6,
  dpi = 300
)


# 13. GRAPHIQUE 2 : COURBES DE LORENZ EN 2025
# ============================================================

lorenz_data <- income %>%
  filter(Year == 2025) %>%
  pivot_longer(
    cols = all_of(deciles),
    names_to = "Decile",
    values_to = "Share"
  ) %>%
  mutate(
    Decile = factor(
      Decile,
      levels = deciles
    )
  ) %>%
  arrange(Country, Decile) %>%
  group_by(Country) %>%
  mutate(
    Population = row_number() * 10,
    Cumulative_Income = cumsum(Share) * 100
  ) %>%
  ungroup()

# Ajouter le point initial (0%, 0%)
lorenz_start <- lorenz_data %>%
  distinct(Country) %>%
  mutate(
    Population = 0,
    Cumulative_Income = 0
  )

lorenz_data <- bind_rows(
  lorenz_start,
  lorenz_data
)

plot_lorenz <- ggplot(
  lorenz_data,
  aes(
    x = Population,
    y = Cumulative_Income,
    color = Country
  )
) +
  geom_abline(
    intercept = 0,
    slope = 1,
    linetype = "dashed",
    color = "black"
  ) +
  geom_line(linewidth = 1) +
  geom_point(size = 1.5) +
  labs(
    title = "Courbes de Lorenz par pays en 2025",
    x = "Part cumulée de la population (%)",
    y = "Part cumulée du revenu (%)",
    color = "Pays"
  ) +
  coord_equal(
    xlim = c(0, 100),
    ylim = c(0, 100)
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(
      hjust = 0.5,
      face = "bold"
    )
  )

print(plot_lorenz)

ggsave(
  file.path(output_path, "02_lorenz_2025.png"),
  plot_lorenz,
  width = 10,
  height = 6,
  dpi = 300
)


# 14. GRAPHIQUE 3 : EVOLUTION DU TOP 10%
# ============================================================

plot_top10 <- ggplot(
  results,
  aes(
    x = Year,
    y = Top10,
    color = Country
  )
) +
  geom_line(linewidth = 1) +
  geom_point(size = 1.2) +
  labs(
    title = "Top 10% Income Share (1980-2025)",
    x = "Année",
    y = "Part du revenu détenue par les 10% les plus riches (%)",
    color = "Pays"
  ) +
  scale_x_continuous(
    breaks = seq(1980, 2025, by = 5)
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(
      hjust = 0.5,
      face = "bold"
    )
  )

print(plot_top10)

ggsave(
  file.path(output_path, "03_top10_evolution.png"),
  plot_top10,
  width = 10,
  height = 6,
  dpi = 300
)


# 15. GRAPHIQUE 4 : EVOLUTION DU BOTTOM 50%
# ============================================================

plot_bottom50 <- ggplot(
  results,
  aes(
    x = Year,
    y = Bottom50,
    color = Country
  )
) +
  geom_line(linewidth = 1) +
  geom_point(size = 1.2) +
  labs(
    title = "Bottom 50% Income Share (1980-2025)",
    x = "Année",
    y = "Part du revenu détenue par les 50% les moins riches (%)",
    color = "Pays"
  ) +
  scale_x_continuous(
    breaks = seq(1980, 2025, by = 5)
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(
      hjust = 0.5,
      face = "bold"
    )
  )

print(plot_bottom50)

ggsave(
  file.path(output_path, "04_bottom50_evolution.png"),
  plot_bottom50,
  width = 10,
  height = 6,
  dpi = 300
)


# 16. ANALYSE DES CODES DE QUALITE
# ============================================================

glimpse(quality)

# Distribution des codes de qualité
quality_distribution <- quality %>%
  select(all_of(deciles)) %>%
  pivot_longer(
    cols = everything(),
    names_to = "Decile",
    values_to = "Quality_Code"
  ) %>%
  count(Quality_Code) %>%
  mutate(
    Percentage = n / sum(n) * 100
  )

print(quality_distribution)


# 17. EXPORTATION DES TABLEAUX DE SYNTHESE
# ============================================================

write_csv(
  comparison,
  file.path(output_path, "comparison_1980_2025.csv")
)

write_csv(
  gini_summary,
  file.path(output_path, "gini_summary.csv")
)

write_csv(
  quality_distribution,
  file.path(output_path, "quality_distribution.csv")
)


# 18. VERIFICATION FINALE
# ============================================================

cat("\n========== VERIFICATION FINALE ==========\n")

cat("Nombre d'observations :", nrow(income), "\n")

cat("Nombre de pays :", n_distinct(income$Country), "\n")

cat(
  "Période :",
  min(income$Year),
  "-",
  max(income$Year),
  "\n"
)

cat(
  "Nombre de valeurs Gini calculées :",
  sum(!is.na(results$Gini)),
  "\n"
)

cat(
  "Moyenne de la somme des déciles :",
  mean(income$total_share, na.rm = TRUE),
  "\n"
)

cat("\nFichiers enregistrés dans :\n")
cat(output_path, "\n")

cat("\n========== FIN DU SCRIPT ==========\n")
