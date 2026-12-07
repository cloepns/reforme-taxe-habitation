# build_stats_th.R ----
# Reproduit les figures de taux de TH selon la taille des communes
# (2 découpages : standard et fin), + décomposition/dispersion/tourisme
# Miroir de build_stats_tf.R, adapté pour la TH
# Input  : data/final/panel_analyse.parquet
#          data/raw/insee/EIMC_CHANGE_2000_2024.csv
# Output : output/stats_th/*.png

# 1. Setup ----
library(here)
library(data.table)
library(arrow)
library(ggplot2)

source(here("script", "stat_des", "fonctions_graphs.R"))

final    <- here("data", "final")
stats_th <- here("output", "stats_th")
dir.create(stats_th, showWarnings = FALSE)

pf <- as.data.table(read_parquet(file.path(final, "panel_analyse")))

# 2. Préparation des variables ----
## Population et taille ----
cat("NA sur pop_num :", pf[, sum(is.na(pop_tot_12))], "\n")
pf[, pop_num := as.numeric(pop_tot_12)]
pf[, taille  := classify_taille_fine(pop_num)]

annees <- sort(unique(pf$annee))

## Variations annuelles (deltas) ----
setorder(pf, idcom, annee)
pf[, th_com_lag  := shift(th_com_vote),  by = idcom]
pf[, th_epci_lag := shift(th_epci_vote), by = idcom]

pf[, delta_th_com_vote  := th_com_vote  - th_com_lag]
pf[, delta_th_epci_vote := th_epci_vote - th_epci_lag]
pf[, delta_bloc_vote    := delta_th_com_vote + delta_th_epci_vote]

# 3. Spécification du taux TH ----
spec_th <- list(
  var_com  = "th_com_vote",
  var_epci = "th_epci_vote",
  var_bloc = "bloc_vote",
  ylab     = "Taux de taxe d'habitation",
  prefixe  = "th"
)

# 4. Figures - découpage standard (6 classes lisibles) ----
pf[, taille := classify_taille_standard(pop_num)]
build_figures_taux(pf, spec_th, couleurs_standard, ordre_standard, annees, stats_th)

# niveau bloc : tendance légère à la hausse
# au niveau de la com : tendance à la baisse
# au niveau de l'interco : tendance à la hausse

# 5. Figures - découpage fin (calé sur quantiles) ----
pf[, taille := classify_taille_fine(pop_num)]
build_figures_taux(pf, spec_th, couleurs_fine, ordre_fine, annees, stats_th, suffixe = "2")

# 6. Décomposition des variations du bloc communal, par taille ----
## 6a. Version brute (toutes communes) ----
build_decomposition_bloc(
  pf, "delta_th_com_vote", "delta_th_epci_vote", "delta_bloc_vote",
  ordre_fine, annees, ruptures, guide_ruptures,
  caption = "Contribution de la commune et de l'EPCI à la variation annuelle du taux du bloc communal",
  fichier_sortie = file.path(stats_th, "fig5_decomposition_niveau.png"),
  gel_obj = gel_taux
)
# pas d'effet miroir la plupart des années (2015-2016, 2018-2022, 2023-2025) :
# commune et EPCI bougent dans le même sens et de faible amplitude, à part 2017
## 6b. Résultat chiffré 2017 : effet du mouvement EPCI ----
resultat_2017 <- pf[annee == 2017 & !is.na(mvtepci_reel) &
                      !is.na(delta_th_com_vote) & !is.na(delta_th_epci_vote), .(
                        delta_commune = round(mean(delta_th_com_vote,  na.rm = TRUE), 2),
                        delta_epci    = round(mean(delta_th_epci_vote, na.rm = TRUE), 2),
                        n             = .N
                      ), by = mvtepci_reel][order(mvtepci_reel)]
print(resultat_2017)
# 42 % sans mvt epci, 58 % avec mvt epci
# manque 5 communes sans mvtepci_reel déjà id dans build_panel_final 52033, 52124, 52266, 52278, 52465

## 6c. Décomposition, hors mouvement EPCI (mvtepci_reel == 0) ----
build_decomposition_bloc(
  pf, "delta_th_com_vote", "delta_th_epci_vote", "delta_bloc_vote",
  ordre_fine, annees, ruptures, guide_ruptures,
  caption = "Décomposition de la variation du bloc communal, communes hors mouvement EPCI (mvtepci_reel=0)",
  fichier_sortie = file.path(stats_th, "fig6_decomposition_niveau_mvtepci0.png"),
  mvtepci_filtre = 0, gel_obj = gel_taux
)
# une fois le bruit institutionnel retiré : taux TH communal et EPCI varient
# à la hausse ensemble, pas de compensation stratégique pour ces communes stables

## 6d. Décomposition, ensemble des communes (pas de facette par taille) ----
dt_ens <- pf[annee %in% 2015:2022 & !is.na(delta_th_com_vote) & !is.na(delta_th_epci_vote), .(
  Commune = mean(delta_th_com_vote,  na.rm = TRUE),
  EPCI    = mean(delta_th_epci_vote, na.rm = TRUE),
  Bloc    = mean(delta_bloc_vote,    na.rm = TRUE)
), by = annee][order(annee)]

dt_ens_long <- melt(dt_ens, id.vars = c("annee", "Bloc"),
                    measure.vars = c("Commune", "EPCI"),
                    variable.name = "echelon", value.name = "contribution")

fig6d <- ggplot() +
  gel_taux +
  ggnewscale::new_scale_fill() +
  geom_col(data = dt_ens_long, aes(x = annee, y = contribution, fill = echelon),
           position = "stack", width = 0.7, alpha = 0.85) +
  geom_line(data = dt_ens, aes(x = annee, y = Bloc, group = 1), colour = "black", linewidth = 0.8) +
  geom_point(data = dt_ens, aes(x = annee, y = Bloc), colour = "black", size = 1.2) +
  geom_hline(yintercept = 0, colour = "grey40", linewidth = 0.4) +
  ruptures +
  scale_x_continuous(breaks = 2015:2022) +
  coord_cartesian(xlim = c(2013.6, 2022.4), expand = FALSE) +   # <- coupe le cadre proprement
  scale_fill_manual(values = c("Commune" = "#00BFC4", "EPCI" = "#F8766D"),
                    name = "Contribution",
                    guide = guide_legend(order = 3)) +
  labs(x = "Année", y = "Variation du taux (points)",
       caption = "Contribution de la commune et de l'EPCI à la variation annuelle du taux du bloc communal, ensemble des communes") +
  theme_figures +
  guide_ruptures

ggsave(file.path(stats_th, "fig6d_decomposition_ensemble.png"), fig6d, width = 9, height = 5.5, dpi = 300)


# 7. Evolution de la part EPCI ----
pf[, part_epci := th_epci_vote / bloc_vote * 100]
dt_part <- pf[mvtepci_reel == 0 & !is.na(part_epci), .(part_epci = mean(part_epci, na.rm = TRUE)), by = .(annee, taille)]
dt_part[, taille := factor(taille, levels = ordre_fine[ordre_fine != "Ensemble"])]

fig7 <- ggplot(dt_part, aes(x = annee, y = part_epci, colour = taille)) +
  gel_taux +
  geom_line(linewidth = 1) +
  ruptures +
  scale_x_continuous(breaks = annees) +
  scale_colour_manual(values = couleurs_fine, name = "Taille de commune") +
  labs(x = "Année", y = "Part de l'EPCI dans le taux du bloc communal (%)",
       caption = "Part de la fiscalité intercommunale dans le taux de TH du bloc communal, hors mouvement EPCI",
       tag = "Source : INSEE, DGFIP") +
  theme_figures +
  guide_ruptures

ggsave(file.path(stats_th, "fig7_part_epci_mvtepci0.png"), fig7, width = 9, height = 5.5, dpi = 300)

# 8. Dispersion ou convergence ----
dt_disp <- pf[mvtepci_reel == 0, .(
  sd_com  = sd(th_com_vote, na.rm = TRUE),
  sd_epci = sd(th_epci_vote, na.rm = TRUE)
), by = annee]
print(dt_disp[order(annee)])

# 9. Contrefactuel : la hausse 2023 est-elle un rattrapage ou une vraie tendance ? ----
contrefactuel_th <- build_contrefactuel(
  pf, "bloc_vote", annees_pre = 2015:2019, annees_rupture = c(2020, 2023),
  ylab = "Taux du bloc communal (moyenne)",
  titre = "Rattrapage ou nouvelle dynamique ? Taux observé vs tendance pré-gel extrapolée",
  fichier_sortie = file.path(stats_th, "fig10_contrefactuel_rattrapage.png")
)
print(contrefactuel_th$data[annee >= 2020])

message("Pipeline TH (figures + robustesse mvtepci_reel + contrefactuel) terminé.")