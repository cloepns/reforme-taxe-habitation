# fonctions_graphs.R ----
# Fonctions et éléments graphiques réutilisés par build_stats_th.R et
# build_stats_tf.R.
# A sourcer avec : source(here("script", "stat_des", "fonctions_graphs.R"))

library(here)
library(data.table)
library(arrow)
library(ggplot2)
library(ggnewscale)

# =============================================================================
# 1. STYLE GRAPHIQUE ----
# =============================================================================

# Met en minuscule la première lettre d'une chaîne (ex: "Taux de TH" -> "taux de TH")
minuscule_debut <- function(x) {
  paste0(tolower(substr(x, 1, 1)), substr(x, 2, nchar(x)))
}

theme_figures <- theme_grey() +
  theme(legend.title  = element_text(size = 9),
        axis.title    = element_text(size = 9),
        axis.text.x   = element_text(angle = 45, hjust = 1),
        plot.caption  = element_text(size = 8, hjust = 0),
        plot.subtitle = element_text(size = 7.5, colour = "grey40"),
        legend.spacing.y = unit(-8, "pt"),   # resserre l'écart entre boîtes de légende empilées
        plot.tag.position = c(0.99, 0.01),
        plot.tag = element_text(size = 6, colour = "grey40", hjust = 1))

# =============================================================================
# 2. RUPTURES REGLEMENTAIRES ----
# =============================================================================
# Deux jeux d'objets, propres à chaque taxe (ne pas redéfinir dans les scripts
# qui sourcent ce fichier -- utiliser directement ruptures/gel_taux pour la TH,
# ruptures_tf/guide_ruptures_tf pour la TFPB).

## 2a. TH : dégrèvement 2018, suppression RS/LV 2023, gel légal 2020-2022 ----

ruptures_df <- data.table(
  xintercept = c(2017, 2023),
  rupture    = factor(
    c("Choc: réforme TH", "TH pour RS et LV uniquement"),
    levels = c("Choc: réforme TH", "TH pour RS et LV uniquement")
  )
)

ruptures <- list(
  geom_vline(data = ruptures_df,
             aes(xintercept = xintercept, linetype = rupture),
             colour = "grey30", linewidth = 0.6, alpha = 0.7),
  scale_linetype_manual(values = c("dashed", "dotted"), name = "Rupture réglementaire")
)

guide_ruptures <- guides(
  colour   = guide_legend(order = 1),
  linetype = guide_legend(order = 2, override.aes = list(colour = "grey30"))
)

# Gel légal des taux TH (art. 16 LFI 2020) : gel légal, pas juste un
# désincitatif financier -- les communes n'avaient pas le droit de
# modifier leur taux TH pendant cette période.
# Légende propre, positionnée juste après "Rupture réglementaire" (order=3).
periode_gel <- data.frame(
  xmin = 2020, xmax = 2022, ymin = -Inf, ymax = Inf,
  periode = "Gel légal des taux TH (2020-2022)"
)

gel_taux <- list(
  geom_rect(data = periode_gel,
            aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax, fill = periode),
            inherit.aes = FALSE, alpha = 0.15),
  scale_fill_manual(values = c("Gel légal des taux TH (2020-2022)" = "grey40"),
                    name = NULL,
                    guide = guide_legend(order = 3))
)

## 2b. TF : transfert de la part départementale de TFPB aux communes (2021) ----
# Pas de dégrèvement, pas de gel légal, pas de RS/LV pour la TFPB -- rupture
# propre : saut de niveau (pas un gel de taux), cf. build_stats_tf.R section 4bis.

ruptures_tf_df <- data.table(
  xintercept = 2021,
  rupture    = factor("Transfert part départementale TFPB",
                      levels = "Transfert part départementale TFPB")
)

ruptures_tf <- list(
  geom_vline(data = ruptures_tf_df,
             aes(xintercept = xintercept, linetype = rupture),
             colour = "grey30", linewidth = 0.6, alpha = 0.7),
  scale_linetype_manual(values = "dashed", name = "Rupture réglementaire")
)

guide_ruptures_tf <- guides(
  colour   = guide_legend(order = 1),
  linetype = guide_legend(order = 2, override.aes = list(colour = "grey30"))
)

# =============================================================================
# 3. DECOUPAGES DE TAILLE DE COMMUNE ----
# =============================================================================
# Deux découpages disponibles : "standard" (6 classes lisibles, bornes
# rondes) et "fin" (calé sur les quantiles réels de population). Le fin est
# recommandé par défaut (le standard écrase ~70% du panel dans une seule
# classe) ; le standard reste utile pour comparaison / lisibilité rapide.

classify_taille_standard <- function(pop_num) {
  fcase(
    pop_num <  1000,                       "Moins de 1 000 hab.",
    pop_num >= 1000  & pop_num <  3000,    "1 000 – 3 000 hab.",
    pop_num >= 3000  & pop_num <  5000,    "3 000 – 5 000 hab.",
    pop_num >= 5000  & pop_num <  20000,   "5 000 – 20 000 hab.",
    pop_num >= 20000 & pop_num <  100000,  "20 000 – 100 000 hab.",
    pop_num >= 100000,                     "Plus de 100 000 hab.",
    default = NA_character_
  )
}

couleurs_standard <- c(
  "Moins de 1 000 hab."    = "#F8766D",
  "1 000 – 3 000 hab."     = "#7CAE00",
  "3 000 – 5 000 hab."     = "#00BFC4",
  "5 000 – 20 000 hab."    = "#C77CFF",
  "20 000 – 100 000 hab."  = "#00BA38",
  "Plus de 100 000 hab."   = "#C4A900",
  "Ensemble"               = "#FF61CC"
)

ordre_standard <- c(
  "Moins de 1 000 hab.", "1 000 – 3 000 hab.", "3 000 – 5 000 hab.",
  "5 000 – 20 000 hab.", "20 000 – 100 000 hab.", "Plus de 100 000 hab.",
  "Ensemble"
)

classify_taille_fine <- function(pop_num) {
  fcase(
    pop_num <  200,                      "Moins de 200 hab.",      # ~10%
    pop_num >= 200   & pop_num <  500,   "200 – 500 hab.",         # ~10-30%
    pop_num >= 500   & pop_num <  1000,  "500 – 1 000 hab.",       # ~30-60%
    pop_num >= 1000  & pop_num <  3000,  "1 000 – 3 000 hab.",     # ~60-90%
    pop_num >= 3000  & pop_num <  20000, "3 000 – 20 000 hab.",    # ~90-99%
    pop_num >= 20000,                    "Plus de 20 000 hab.",    # top 1%
    default = NA_character_
  )
}

couleurs_fine <- c(
  "Moins de 200 hab."      = "#F8766D",
  "200 – 500 hab."         = "#7CAE00",
  "500 – 1 000 hab."       = "#00BFC4",
  "1 000 – 3 000 hab."     = "#C77CFF",
  "3 000 – 20 000 hab."    = "#00BA38",
  "Plus de 20 000 hab."    = "#C4A900",
  "Ensemble"               = "#FF61CC"
)

ordre_fine <- c(
  "Moins de 200 hab.", "200 – 500 hab.", "500 – 1 000 hab.",
  "1 000 – 3 000 hab.", "3 000 – 20 000 hab.", "Plus de 20 000 hab.",
  "Ensemble"
)

# =============================================================================
# 4. AGREGATION ----
# =============================================================================

# agg_taille() : agrège `var` par (annee, taille), ajoute une ligne "Ensemble".
#   data          : data.table (le panel filtré, ex: pf)
#   var           : nom de la colonne à moyenner (chaîne de caractères)
#   ordre_legende : ordre_standard ou ordre_fine
agg_taille <- function(data, var, ordre_legende) {
  by_taille <- data[!is.na(get(var)),
                    .(val = mean(get(var), na.rm = TRUE)),
                    by = .(annee, taille)]
  all_line  <- data[!is.na(get(var)),
                    .(val = mean(get(var), na.rm = TRUE), taille = "Ensemble"),
                    by = annee]
  dt <- rbind(by_taille, all_line)
  dt[, taille := factor(taille, levels = ordre_legende)]
}

# =============================================================================
# 5. FIGURES GENERIQUES : EVOLUTION D'UN TAUX PAR TAILLE ----
# =============================================================================
# fig_taux_taille_generic() + build_figures_taux_generic() sont les fonctions
# de base, paramétrables en ruptures/gel. build_figures_taux() (TH) et
# build_figures_taux_tf() (TF) sont des wrappers qui figent ces paramètres.

# fig_taux_taille_generic() : une courbe d'évolution annuelle par taille de commune.
#   variation : TRUE ajoute une ligne horizontale à 0 (utile pour les deltas)
fig_taux_taille_generic <- function(data, var, ylab, caption,
                                    couleurs, ordre_legende, annees,
                                    ruptures_obj, guide_obj, gel_obj = NULL,
                                    variation = FALSE) {
  
  dt <- agg_taille(data, var, ordre_legende)
  
  p <- ggplot(dt, aes(x = annee, y = val, colour = taille,
                      linewidth = ifelse(taille == "Ensemble", 1.3, 0.5)))
  
  if (!is.null(gel_obj)) p <- p + gel_obj
  
  p <- p +
    geom_line() +
    scale_linewidth_identity()
  
  if (variation) {
    p <- p + geom_hline(yintercept = 0, linetype = "solid", colour = "grey50", linewidth = 0.3)
  }
  
  p +
    ruptures_obj +
    scale_x_continuous(breaks = annees) +
    scale_colour_manual(values = couleurs, name = "Taille de commune") +
    labs(x = "Année", y = ylab, caption = caption, tag = "Source : INSEE, DGFIP") +
    theme_figures +
    guide_obj
}

# build_figures_taux_generic() : génère et sauvegarde 4 figures (bloc / commune
# / EPCI / variation), à partir d'une spécification de variables.
#   taux_spec : liste avec var_com, var_epci, var_bloc, ylab, prefixe
#   ex : list(var_com = "th_com_vote", var_epci = "th_epci_vote",
#             var_bloc = "bloc_vote", ylab = "Taux de taxe d'habitation",
#             prefixe = "th")
build_figures_taux_generic <- function(pf, taux_spec, couleurs, ordre_legende,
                                       annees, dossier_sortie,
                                       ruptures_obj = ruptures,
                                       guide_obj = guide_ruptures,
                                       gel_obj = gel_taux,
                                       suffixe = "") {
  
  var_com  <- taux_spec$var_com
  var_epci <- taux_spec$var_epci
  var_bloc <- taux_spec$var_bloc
  ylab     <- taux_spec$ylab
  prefixe  <- taux_spec$prefixe
  
  fig1 <- fig_taux_taille_generic(pf, var_bloc, ylab, caption = paste0(
    "Evolution du ", minuscule_debut(ylab), " du bloc communal selon la taille des communes"),
    couleurs, ordre_legende, annees, ruptures_obj, guide_obj, gel_obj)
  
  fig2 <- fig_taux_taille_generic(pf, var_com, ylab, caption = paste0(
    "Evolution du ", minuscule_debut(ylab), " communal selon la taille des communes"),
    couleurs, ordre_legende, annees, ruptures_obj, guide_obj, gel_obj)
  
  fig3 <- fig_taux_taille_generic(pf, var_epci, ylab, caption = paste0(
    "Evolution du ", minuscule_debut(ylab), " intercommunal selon la taille des communes"),
    couleurs, ordre_legende, annees, ruptures_obj, guide_obj, gel_obj)
  
  var_delta <- paste0("delta_", var_com)
  pf[order(idcom, annee), (paste0(var_com, "_lag")) := shift(get(var_com), 1), by = idcom]
  pf[, (var_delta) := get(var_com) - get(paste0(var_com, "_lag"))]
  
  fig4 <- fig_taux_taille_generic(pf, var_delta, paste("Variation du", ylab), caption = paste0(
    "Variation annuelle du ", minuscule_debut(ylab), " communal selon la taille des communes"),
    couleurs, ordre_legende, annees, ruptures_obj, guide_obj, gel_obj, variation = TRUE)
  
  ggsave(file.path(dossier_sortie, paste0("fig1", suffixe, "_bloc_communal_", prefixe, ".png")), fig1, width = 9, height = 5.5, dpi = 300)
  ggsave(file.path(dossier_sortie, paste0("fig2", suffixe, "_commune_", prefixe, ".png")),       fig2, width = 9, height = 5.5, dpi = 300)
  ggsave(file.path(dossier_sortie, paste0("fig3", suffixe, "_epci_", prefixe, ".png")),          fig3, width = 9, height = 5.5, dpi = 300)
  ggsave(file.path(dossier_sortie, paste0("fig4", suffixe, "_variation_", prefixe, ".png")),     fig4, width = 9, height = 5.5, dpi = 300)
  
  invisible(list(fig1 = fig1, fig2 = fig2, fig3 = fig3, fig4 = fig4))
}

# Wrapper TH : ruptures/gel TH par défaut, appel inchangé pour les scripts existants
build_figures_taux <- function(pf, taux_spec, couleurs, ordre_legende,
                               annees, dossier_sortie, suffixe = "") {
  build_figures_taux_generic(pf, taux_spec, couleurs, ordre_legende, annees,
                             dossier_sortie, ruptures_obj = ruptures,
                             guide_obj = guide_ruptures, gel_obj = gel_taux,
                             suffixe = suffixe)
}

# Wrapper TF : ruptures TF, pas de gel (spécifique TH)
build_figures_taux_tf <- function(pf, taux_spec, couleurs, ordre_legende,
                                  annees, dossier_sortie,
                                  ruptures_obj = ruptures_tf,
                                  guide_obj = guide_ruptures_tf,
                                  suffixe = "") {
  build_figures_taux_generic(pf, taux_spec, couleurs, ordre_legende, annees,
                             dossier_sortie, ruptures_obj = ruptures_obj,
                             guide_obj = guide_obj, gel_obj = NULL,
                             suffixe = suffixe)
}

# =============================================================================
# 6. DECOMPOSITION DU BLOC COMMUNAL (commune + EPCI) ----
# =============================================================================
# Remplace les blocs dupliqués "dt/dt_long/ggplot/ggsave" qui apparaissaient
# 2x dans chaque script (brut + filtré mvtepci_reel==0) et donc 4x au total sur
# TH+TF. Utilisée par build_stats_th.R (sections 6/6bis) et build_stats_tf.R
# (sections 6a/6c) -- ne pas dupliquer ce code dans ces scripts.

# build_decomposition_bloc() : barres empilées (contribution commune/EPCI) +
# ligne du bloc total, facettées par taille de commune.
#   mvtepci_filtre : NULL (aucun filtre), 0 (hors mouvement) ou 1 (mouvement seul)
build_decomposition_bloc <- function(pf, var_com, var_epci, var_bloc,
                                     ordre_legende, annees,
                                     ruptures_obj, guide_obj,
                                     caption, fichier_sortie,
                                     mvtepci_filtre = NULL, gel_obj = NULL) {
  
  data <- pf
  if (!is.null(mvtepci_filtre)) data <- data[mvtepci_reel == mvtepci_filtre]
  
  dt <- data[!is.na(get(var_com)) & !is.na(get(var_epci)) & !is.na(taille), .(
    Commune = mean(get(var_com),  na.rm = TRUE),
    EPCI    = mean(get(var_epci), na.rm = TRUE),
    Bloc    = mean(get(var_bloc), na.rm = TRUE)
  ), by = .(annee, taille)]
  
  dt_long <- melt(dt, id.vars = c("annee", "taille", "Bloc"),
                  measure.vars = c("Commune", "EPCI"),
                  variable.name = "echelon", value.name = "contribution")
  dt_long[, taille := factor(taille, levels = ordre_legende[ordre_legende != "Ensemble"])]
  dt[, taille := factor(taille, levels = ordre_legende[ordre_legende != "Ensemble"])]
  
  p <- ggplot()
  if (!is.null(gel_obj)) p <- p + gel_obj + ggnewscale::new_scale_fill()
  
  p <- p +
    geom_col(data = dt_long, aes(x = annee, y = contribution, fill = echelon),
             position = "stack", width = 0.7, alpha = 0.85) +
    geom_line(data = dt, aes(x = annee, y = Bloc, group = 1), colour = "black", linewidth = 0.8) +
    geom_point(data = dt, aes(x = annee, y = Bloc), colour = "black", size = 1.2) +
    geom_hline(yintercept = 0, colour = "grey40", linewidth = 0.4) +
    ruptures_obj +
    facet_wrap(~ taille, ncol = 3) +
    scale_x_continuous(breaks = annees) +
    scale_fill_manual(values = c("Commune" = "#00BFC4", "EPCI" = "#F8766D"),
                      name = "Contribution",
                      guide = guide_legend(order = 4)) +
    labs(x = "Année", y = "Variation du taux (points)", caption = caption,
         tag = "Source : INSEE, DGFIP") +
    theme_figures +
    theme(axis.text.x = element_text(angle = 45, hjust = 1, size = 7),
          strip.text  = element_text(size = 8, face = "bold")) +
    guide_obj
  
  ggsave(fichier_sortie, p, width = 12, height = 7, dpi = 300)
  invisible(p)
}

# =============================================================================
# 7. MECANISME MVTEPCI : type d'événement + convergence par le haut ----
# =============================================================================
# Segmente le delta EPCI par type d'événement (fusion pure / ajustement
# ordinaire / disparition EPCI) et teste la convergence par le haut
# (corrélation niveau initial / delta), avec comparaison mvtepci_reel==0/1.
# Utilisée par build_stats_th.R (section 10) et build_stats_tf.R (section 9).

# analyse_mecanisme_mvtepci() : classe les communes par type de mouvement EPCI
# l'année cible, puis compare le delta moyen et la corrélation niveau/delta
# entre communes en mouvement et communes stables.
analyse_mecanisme_mvtepci <- function(pf, annee_cible, var_epci_lag, var_delta_epci,
                                      chemin_eimc = here("data", "raw", "insee", "EIMC_CHANGE_2000_2024.csv")) {
  
  mvt_raw_detail <- fread(chemin_eimc, encoding = "UTF-8")
  setnames(mvt_raw_detail, "insee", "idcom")
  
  transition <- paste0(annee_cible - 1, "_", annee_cible)
  col_pure_merger <- paste0("pure_merger_", transition)
  col_diff_lists  <- paste0("diff_lists_", transition)
  col_eimc_life   <- paste0("EIMC_life_", transition)
  
  detail <- mvt_raw_detail[, .(idcom,
                               pure_merger = as.integer(get(col_pure_merger)),
                               diff_lists  = as.integer(get(col_diff_lists)),
                               disap       = as.integer(get(col_eimc_life) == "disap")
  )]
  
  pf_detail <- merge(pf[annee == annee_cible], detail, by = "idcom", all.x = TRUE)
  
  pf_detail[, type_mvt := fcase(
    pure_merger == 1, "Fusion pure",
    diff_lists == 1,  "Ajustement ordinaire",
    disap == 1,       "Disparition EPCI",
    default = "Stable"
  )]
  
  resume_type <- pf_detail[type_mvt != "Stable", .(
    delta_epci_moy = mean(get(var_delta_epci), na.rm = TRUE),
    pct_hausse     = mean(get(var_delta_epci) > 0, na.rm = TRUE) * 100,
    n = .N
  ), by = type_mvt]
  
  cor_mvtepci1 <- pf[mvtepci_reel == 1 & annee == annee_cible,
                     cor(get(var_epci_lag), get(var_delta_epci), use = "complete.obs")]
  cor_mvtepci0 <- pf[mvtepci_reel == 0 & annee == annee_cible,
                     cor(get(var_epci_lag), get(var_delta_epci), use = "complete.obs")]
  
  list(par_type = resume_type, cor_mvtepci1 = cor_mvtepci1, cor_mvtepci0 = cor_mvtepci0)
}

# fig_convergence_mvtepci() : nuage de points taux initial (avant transition)
# vs variation, communes mvtepci_reel==1 uniquement, avec droite de régression.
fig_convergence_mvtepci <- function(pf, annee_cible, var_epci_lag, var_delta_epci,
                                    xlab, ylab, titre) {
  ggplot(pf[mvtepci_reel == 1 & annee == annee_cible & !is.na(get(var_epci_lag)) & !is.na(get(var_delta_epci))],
         aes(x = get(var_epci_lag), y = get(var_delta_epci))) +
    geom_point(alpha = 0.15, size = 0.6) +
    geom_smooth(method = "lm", colour = "firebrick") +
    geom_hline(yintercept = 0, colour = "grey50") +
    labs(x = xlab, y = ylab, title = titre, tag = "Source : INSEE, DGFIP") +
    theme_figures
}

# =============================================================================
# 8. CONTREFACTUEL : tendance pré-choc extrapolée vs observé ----
# =============================================================================
# Régression linéaire sur une période pré-choc, extrapolée sur toute la
# période, comparée à l'observé. Usage TH : rattrapage post-gel légal.
# Usage TF : ampleur du saut post-transfert départemental (cf. commentaire
# dans build_stats_tf.R, l'interprétation diffère entre les deux usages).
# Utilisée par build_stats_th.R (section 11) et build_stats_tf.R (section 10).

build_contrefactuel <- function(pf, var_bloc, annees_pre, annees_rupture,
                                ylab, titre, fichier_sortie,
                                label_observe = "Observé",
                                label_contrefactuel = "Tendance pré-choc extrapolée") {
  
  dt_bloc <- pf[mvtepci_reel == 0, .(bloc_moy = mean(get(var_bloc), na.rm = TRUE)), by = annee][order(annee)]
  
  mod <- lm(bloc_moy ~ annee, data = dt_bloc[annee %in% annees_pre])
  dt_bloc[, bloc_contrefactuel := predict(mod, newdata = dt_bloc)]
  dt_bloc[, ecart := round(bloc_moy - bloc_contrefactuel, 3)]
  
  valeurs_couleur <- setNames(c("black", "firebrick"), c(label_observe, label_contrefactuel))
  
  p <- ggplot(dt_bloc, aes(x = annee)) +
    geom_line(aes(y = bloc_moy, colour = label_observe), linewidth = 1) +
    geom_line(aes(y = bloc_contrefactuel, colour = label_contrefactuel),
              linetype = "dashed", linewidth = 1) +
    geom_vline(xintercept = annees_rupture, linetype = "dotted", colour = "grey40") +
    scale_colour_manual(values = valeurs_couleur, name = NULL) +
    labs(x = "Année", y = ylab, title = titre, tag = "Source : INSEE, DGFIP") +
    theme_figures
  
  ggsave(fichier_sortie, p, width = 9, height = 5.5, dpi = 300)
  list(plot = p, data = dt_bloc, modele = mod)
}