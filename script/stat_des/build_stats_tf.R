# build_stats_tf.R ----
# Reproduit les figures de taux de TFPB selon la taille des communes
# (découpage fin uniquement), + décomposition/dispersion + mécanisme
# mvtepci_reel + neutralisation officielle du transfert départemental 2021
# Miroir de build_stats_th.R, adapté pour la TFPB
# Input  : data/final/panel_analyse.parquet
#          data/raw/insee/EIMC_CHANGE_2000_2024.csv
# Output : output/stats_tf/*.png


# 1. Setup ----
library(here)
library(data.table)
library(arrow)
library(ggplot2)

source(here("script", "stat_des", "fonctions_graphs.R"))
# ruptures_tf, guide_ruptures_tf déjà définis dans fonctions_graphs.R (section 2b)

final    <- here("data", "final")
stats_tf <- here("output", "stats_tf")
dir.create(stats_tf, showWarnings = FALSE)


pf <- as.data.table(read_parquet(file.path(final, "panel_analyse")))

# 2. Préparation des variables ----
## Population ----
cat("NA sur pop_num :", pf[, sum(is.na(pop_tot_12))], "\n")
pf[, pop_num := as.numeric(pop_tot_12)]
pf[, taille  := classify_taille_fine(pop_num)]

annees <- sort(unique(pf$annee))

# 3. Spécification du taux TF (version nettoyée) ----
spec_tf <- list(
  var_com  = "tf_com_vote_net",
  var_epci = "tf_epci_vote",
  var_bloc = "bloc_vote_tf",
  ylab     = "Taux de taxe foncière (TFPB)",
  prefixe  = "tf"
)

# 3bis. Figure de documentation : brut vs net, pour montrer l'effet de la neutralisation ----
dt_doc <- pf[mvtepci_reel == 0, .(
  brut = mean(bloc_vote_tf_brut, na.rm = TRUE),
  net  = mean(bloc_vote_tf,      na.rm = TRUE)
), by = annee][order(annee)]
print(dt_doc)

dt_doc_long <- melt(dt_doc, id.vars = "annee", variable.name = "version", value.name = "taux")

fig_doc <- ggplot(dt_doc_long, aes(x = annee, y = taux, colour = version)) +
  geom_line(linewidth = 1) +
  ruptures_tf +
  scale_colour_manual(values = c("brut" = "firebrick", "net" = "black"),
                      labels = c("Brut (avec transfert)", "Neutralisé (E42)"), name = NULL) +
  labs(x = "Année", y = "Taux du bloc communal TFPB (moyenne)",
       title = "Effet de la neutralisation du transfert départemental 2021",
       tag = "Source : INSEE, DGFIP") +
  theme_figures +
  guide_ruptures_tf

ggsave(file.path(stats_tf, "fig4bis_tf_brut_vs_net.png"), fig_doc, width = 9, height = 5.5, dpi = 300)
# saut brut : +17 à +23 pts en 2021 (cf. fig4 standard) -> quasi résorbé
# après neutralisation (+0.20 pt entre 2020 et 2021 en version nette)

# 4. Figures - découpage fin uniquement (version nettoyée) ----
build_figures_taux_tf(pf, spec_tf, couleurs_fine, ordre_fine, annees, stats_tf)

# 5. Décomposition des variations du bloc communal, par taille ----
## 5bis. Variations annuelles (deltas), sur la version nettoyée ----
setorder(pf, idcom, annee)
pf[, tf_com_lag  := shift(tf_com_vote_net), by = idcom]
pf[, tf_epci_lag := shift(tf_epci_vote),    by = idcom]

pf[, delta_tf_com_vote  := tf_com_vote_net - tf_com_lag]
pf[, delta_tf_epci_vote := tf_epci_vote    - tf_epci_lag]
pf[, delta_bloc_vote_tf := delta_tf_com_vote + delta_tf_epci_vote]

## 5a. Version brute (toutes communes) ----
build_decomposition_bloc(
  pf, "delta_tf_com_vote", "delta_tf_epci_vote", "delta_bloc_vote_tf",
  ordre_fine, annees, ruptures_tf, guide_ruptures_tf,
  caption = "Contribution de la commune et de l'EPCI à la variation annuelle du taux du bloc communal (TFPB, neutralisé)",
  fichier_sortie = file.path(stats_tf, "fig5_tf_decomposition_niveau.png")
)

## 5b. Résultat chiffré 2017 : effet du mouvement EPCI ----
resultat_2017_tf <- pf[annee == 2017 & !is.na(mvtepci_reel) &
                         !is.na(delta_tf_com_vote) & !is.na(delta_tf_epci_vote), .(
                           delta_commune = round(mean(delta_tf_com_vote,  na.rm = TRUE), 2),
                           delta_epci    = round(mean(delta_tf_epci_vote, na.rm = TRUE), 2),
                           n             = .N
                         ), by = mvtepci_reel][order(mvtepci_reel)]
print(resultat_2017_tf)
# rappel TH : delta_epci +1.04 (mvtepci_reel=1) vs +0.11 (mvtepci_reel=0), ratio ~-1

## 5c. Décomposition, hors mouvement EPCI (mvtepci_reel == 0) ----
build_decomposition_bloc(
  pf, "delta_tf_com_vote", "delta_tf_epci_vote", "delta_bloc_vote_tf",
  ordre_fine, annees, ruptures_tf, guide_ruptures_tf,
  caption = "Décomposition de la variation du bloc communal, communes hors mouvement EPCI (mvtepci=0) — TFPB neutralisé",
  fichier_sortie = file.path(stats_tf, "fig6_tf_decomposition_niveau_mvtepci0.png"),
  mvtepci_filtre = 0
)

# 6. Evolution de la part EPCI (version nettoyée) ----
pf[, part_epci_tf := tf_epci_vote / bloc_vote_tf * 100]
dt_part_tf <- pf[mvtepci_reel == 0 & !is.na(part_epci_tf), .(part_epci_tf = mean(part_epci_tf, na.rm = TRUE)), by = .(annee, taille)]
dt_part_tf[, taille := factor(taille, levels = ordre_fine[ordre_fine != "Ensemble"])]

fig7_tf <- ggplot(dt_part_tf, aes(x = annee, y = part_epci_tf, colour = taille)) +
  geom_line(linewidth = 1) +
  ruptures_tf +
  scale_x_continuous(breaks = annees) +
  scale_colour_manual(values = couleurs_fine, name = "Taille de commune") +
  labs(x = "Année", y = "Part de l'EPCI dans le taux du bloc communal (%)",
       caption = "Part de la fiscalité intercommunale dans le taux de TFPB du bloc communal (neutralisé), hors mouvement EPCI",
       tag = "Source : INSEE, DGFIP") +
  theme_figures +
  guide_ruptures_tf

ggsave(file.path(stats_tf, "fig7_tf_part_epci_mvtepci0.png"), fig7_tf, width = 9, height = 5.5, dpi = 300)

# 7. Dispersion ou convergence (version nettoyée) ----
dt_disp_tf <- pf[mvtepci_reel == 0, .(
  sd_com  = sd(tf_com_vote_net, na.rm = TRUE),
  sd_epci = sd(tf_epci_vote,    na.rm = TRUE)
), by = annee]
print(dt_disp_tf[order(annee)])
# le saut artificiel de sd_com en 2021 (visible sur la version brute) doit
# avoir disparu ici -- à vérifier : plus de rupture nette à cette date

# 8. Mécanisme mvtepci_reel=1 : le pattern TH (convergence par le haut) se retrouve-t-il ? ----
mecanisme_2017_tf <- analyse_mecanisme_mvtepci(pf, 2017, "tf_epci_lag", "delta_tf_epci_vote")
print(mecanisme_2017_tf$par_type)
cat("Corrélation niveau initial / delta (mvtepci=1, TFPB) :", mecanisme_2017_tf$cor_mvtepci1, "\n")
cat("Corrélation niveau initial / delta (mvtepci=0, TFPB) :", mecanisme_2017_tf$cor_mvtepci0, "\n")
# rappel TH : -0.49 (mouvement) vs -0.03 (stable)

fig9_tf <- fig_convergence_mvtepci(pf, 2017, "tf_epci_lag", "delta_tf_epci_vote",
                                   xlab = "Taux EPCI avant la transition (2016)",
                                   ylab = "Variation du taux EPCI TFPB (2017)",
                                   titre = "Convergence par le haut ? Taux initial vs variation (TFPB)")
ggsave(file.path(stats_tf, "fig9_tf_convergence_mvtepci1.png"), fig9_tf, width = 8, height = 5.5, dpi = 300)

# 9. Ampleur du transfert départemental 2021 (version nettoyée en référence) ----
# Sur la version nettoyée, on ne s'attend plus à un contrefactuel pertinent
# pour 2021 (le saut a été neutralisé) -- ce test sert surtout à confirmer
# qu'aucune rupture résiduelle ne subsiste après neutralisation.
contrefactuel_tf <- build_contrefactuel(
  pf, "bloc_vote_tf", annees_pre = 2015:2020, annees_rupture = 2021,
  ylab = "Taux du bloc communal TFPB (moyenne, neutralisé)",
  titre = "Résidu après neutralisation : écart à la tendance pré-transfert",
  fichier_sortie = file.path(stats_tf, "fig10_tf_residu_post_neutralisation.png"),
  label_contrefactuel = "Tendance pré-transfert extrapolée"
)
print(contrefactuel_tf$data[annee >= 2020])
# écart attendu proche de 0 en 2021 si la neutralisation est complète

message("Pipeline TF (figures + robustesse mvtepci + neutralisation E42) terminé.")