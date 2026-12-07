# build_stats_base_2014.R ----
# Screening des covariates -- TH vs TFPB
# Structure : 1. Distributions (univarié)  2. Nuages de points (bivarié)
#             3. Table de corrélations (synthèse, covariate vs TH/TFPB)
#             4. Matrice de corrélation entre covariates (colinéarité)
# Toutes les figures sont sauvegardées en PNG pour la présentation.

library(here)
library(data.table)
library(arrow)
library(ggplot2)
library(scales)
library(corrplot)

final     <- here("data", "final")
stats_out <- here("output", "stats_base_2014")
dir.create(stats_out, showWarnings = FALSE)

# Setup ----

pf <- as.data.table(read_parquet(file.path(final, "panel_final")))
pf[, th_com_vote   := fcoalesce(as.numeric(h12vote), as.numeric(h12))]
pf[, tfpb_com_vote := fcoalesce(as.numeric(e12vote), as.numeric(e12))]
pf[, th_epci_vote   := fcoalesce(as.numeric(h32vote), as.numeric(h32))]
pf[, tfpb_epci_vote := fcoalesce(as.numeric(e32vote), as.numeric(e32))]

pf_2014 <- pf[annee == 2014, .(idcom, th_com_vote, tfpb_com_vote,
                               th_epci_vote, tfpb_epci_vote,
                               pop_tot_12, med_nv_13, txcho_12,
                               pct_rs_12, pct_vac_12, pct_rp_12,
                               pct_men_seul_12, pct_men_coupsenf_12,
                               pct_men_coupaenf_12, pct_men_mono_12,
                               nb_hotel_15, nb_camping_15,
                               pct_0014_12, pct_1529_12, pct_3044_12,
                               pct_4559_12, pct_6074_12, pct_7589_12, pct_90p_12)]

pf_2014[, log_pop_tot_12 := log(pop_tot_12)]

message(sprintf("Coupe 2014 : %d communes", nrow(pf_2014)))

theme_couche2 <- theme_grey() +
  theme(plot.caption = element_text(size = 8, hjust = 0),
        axis.title = element_text(size = 10))

# =============================================================================
# 1. DISTRIBUTIONS (univarié) ----
# =============================================================================
# Comparaison directe TH vs TFPB, mêmes bornes d'axe pour lecture directe.

fig_dist_th_tfpb <- ggplot() +
  geom_histogram(data = pf_2014, aes(x = th_com_vote, y = after_stat(density)),
                 bins = 60, fill = "steelblue", alpha = 0.5) +
  geom_histogram(data = pf_2014, aes(x = tfpb_com_vote, y = after_stat(density)),
                 bins = 60, fill = "firebrick", alpha = 0.5) +
  labs(x = "Taux (2014)", y = "Densité",
       title = "Distribution des taux communaux : TH (bleu) vs TFPB (rouge)",
       caption = "Coupe transversale 2014, communes stables") +
  theme_couche2

ggsave(file.path(stats_out, "fig_distribution_th_tfpb.png"), fig_dist_th_tfpb, width = 9, height = 5.5, dpi = 300)
print(fig_dist_th_tfpb)

# Distributions des covariates principales (grille) ----
covariables_test <- c("pop_tot_12", "med_nv_13", "txcho_12", "pct_rs_12",
                      "pct_vac_12", "pct_rp_12", "pct_men_coupsenf_12",
                      "nb_hotel_15", "nb_camping_15")

pf_long <- melt(pf_2014, id.vars = "idcom", measure.vars = covariables_test,
                variable.name = "variable", value.name = "valeur")

fig_dist_covariates <- ggplot(pf_long, aes(x = valeur)) +
  geom_histogram(bins = 50, fill = "darkgreen", alpha = 0.7) +
  facet_wrap(~variable, scales = "free", ncol = 3) +
  labs(x = NULL, y = "Effectif",
       title = "Distribution des covariates (2014)") +
  theme_couche2

ggsave(file.path(stats_out, "fig_distribution_covariates.png"), fig_dist_covariates, width = 11, height = 8, dpi = 300)
print(fig_dist_covariates)

# Distributions population / TH / TFB (portées depuis build_stats_desc.R) ----
distrib_pop <- ggplot(pf_2014[!is.na(pop_tot_12)], aes(x = pop_tot_12)) +
  geom_histogram(bins = 50, fill = "#2C3E50", alpha = 0.8) +
  scale_x_log10(labels = scales::comma) +
  labs(title = "Distribution de la population communale (2012)",
       x = "Population (échelle log)", y = "Nombre de communes") +
  theme_couche2
ggsave(file.path(stats_out, "distrib_pop.png"), distrib_pop, width = 8, height = 5, dpi = 300)

moy_th <- mean(pf_2014$th_com_vote, na.rm = TRUE)
distrib_th_2014 <- ggplot(pf_2014[!is.na(th_com_vote)], aes(x = th_com_vote)) +
  geom_histogram(bins = 50, fill = "#27AE60", alpha = 0.8) +
  geom_vline(xintercept = moy_th, linetype = "dashed", colour = "black") +
  annotate("text", x = moy_th, y = Inf, vjust = 2, hjust = -0.1, size = 3,
           label = paste0("Moyenne : ", round(moy_th, 1), "%")) +
  labs(title = "Distribution du taux de TH communal (2014)",
       x = "Taux TH commune (%)", y = "Nombre de communes") +
  theme_couche2
ggsave(file.path(stats_out, "distrib_th_2014.png"), distrib_th_2014, width = 8, height = 5, dpi = 300)

moy_tfb <- mean(pf_2014$tfpb_com_vote, na.rm = TRUE)
distrib_tfb_2014 <- ggplot(pf_2014[!is.na(tfpb_com_vote)], aes(x = tfpb_com_vote)) +
  geom_histogram(bins = 50, fill = "#8E44AD", alpha = 0.8) +
  geom_vline(xintercept = moy_tfb, linetype = "dashed", colour = "black") +
  annotate("text", x = moy_tfb, y = Inf, vjust = 2, hjust = -0.1, size = 3,
           label = paste0("Moyenne : ", round(moy_tfb, 1), "%")) +
  labs(title = "Distribution du taux de TFB communal (2014)",
       x = "Taux TFB commune (%)", y = "Nombre de communes") +
  theme_couche2
ggsave(file.path(stats_out, "distrib_tfb_2014.png"), distrib_tfb_2014, width = 8, height = 5, dpi = 300)

moy_th_epci <- mean(pf_2014$th_epci_vote, na.rm = TRUE)
distrib_th_epci_2014 <- ggplot(pf_2014[!is.na(th_epci_vote)], aes(x = th_epci_vote)) +
  geom_histogram(bins = 50, fill = "#27AE60", alpha = 0.5) +
  geom_vline(xintercept = moy_th_epci, linetype = "dashed", colour = "black") +
  annotate("text", x = moy_th_epci, y = Inf, vjust = 2, hjust = -0.1, size = 3,
           label = paste0("Moyenne : ", round(moy_th_epci, 1), "%")) +
  labs(title = "Distribution du taux de TH intercommunal (2014)",
       x = "Taux TH EPCI (%)", y = "Nombre de communes") +
  theme_couche2
ggsave(file.path(stats_out, "distrib_th_epci_2014.png"), distrib_th_epci_2014, width = 8, height = 5, dpi = 300)

moy_tfb_epci <- mean(pf_2014$tfpb_epci_vote, na.rm = TRUE)
distrib_tfb_epci_2014 <- ggplot(pf_2014[!is.na(tfpb_epci_vote)], aes(x = tfpb_epci_vote)) +
  geom_histogram(bins = 50, fill = "#8E44AD", alpha = 0.5) +
  geom_vline(xintercept = moy_tfb_epci, linetype = "dashed", colour = "black") +
  annotate("text", x = moy_tfb_epci, y = Inf, vjust = 2, hjust = -0.1, size = 3,
           label = paste0("Moyenne : ", round(moy_tfb_epci, 1), "%")) +
  labs(title = "Distribution du taux de TFB intercommunal (2014)",
       x = "Taux TFB EPCI (%)", y = "Nombre de communes") +
  theme_couche2
ggsave(file.path(stats_out, "distrib_tfb_epci_2014.png"), distrib_tfb_epci_2014, width = 8, height = 5, dpi = 300)

# =============================================================================
# 2. NUAGES DE POINTS (bivarié) ----
# =============================================================================
# Un nuage par covariable, TH (bleu) et TFPB (rouge) superposés, avec lissage.

fig_scatter_grid <- list()
for (v in covariables_test) {
  p <- ggplot(pf_2014, aes(x = .data[[v]])) +
    geom_point(aes(y = th_com_vote), alpha = 0.05, colour = "steelblue", size = 0.5) +
    geom_smooth(aes(y = th_com_vote), method = "loess", colour = "steelblue", se = FALSE) +
    geom_point(aes(y = tfpb_com_vote), alpha = 0.05, colour = "firebrick", size = 0.5) +
    geom_smooth(aes(y = tfpb_com_vote), method = "loess", colour = "firebrick", se = FALSE) +
    labs(x = v, y = "Taux (2014)") +
    theme_couche2
  fig_scatter_grid[[v]] <- p
}

# Sauvegarde individuelle (une image par covariable, pratique pour double écran) ----
for (v in names(fig_scatter_grid)) {
  ggsave(file.path(stats_out, sprintf("fig_scatter_%s.png", v)),
         fig_scatter_grid[[v]], width = 7, height = 5, dpi = 300)
}

# Version grille complète (une seule image, vue d'ensemble) ----
library(gridExtra)
fig_scatter_all <- do.call(gridExtra::arrangeGrob, c(fig_scatter_grid, ncol = 3))
ggsave(file.path(stats_out, "fig_scatter_toutes_covariates.png"), fig_scatter_all, width = 13, height = 10, dpi = 300)

message("Nuages de points sauvegardés individuellement + grille complète.")

# Focus tourisme (déjà identifié comme le plus intéressant) ----
fig_comparaison_rs <- ggplot() +
  geom_point(data = pf_2014, aes(x = pct_rs_12, y = th_com_vote), alpha = 0.05, colour = "steelblue") +
  geom_smooth(data = pf_2014, aes(x = pct_rs_12, y = th_com_vote), method = "loess", colour = "steelblue") +
  geom_point(data = pf_2014, aes(x = pct_rs_12, y = tfpb_com_vote), alpha = 0.05, colour = "firebrick") +
  geom_smooth(data = pf_2014, aes(x = pct_rs_12, y = tfpb_com_vote), method = "loess", colour = "firebrick") +
  labs(x = "% résidences secondaires (2012)", y = "Taux (2014)",
       title = "Comparaison TH (bleu) vs TFPB (rouge) selon la part de résidences secondaires",
       caption = "Note : TH inclut encore les RP en 2014 (avant réforme) ; TFPB ne distingue jamais RP/RS.") +
  theme_couche2

ggsave(file.path(stats_out, "fig_comparaison_tourisme.png"), fig_comparaison_rs, width = 9, height = 5.5, dpi = 300)
print(fig_comparaison_rs)

# Effectifs par tranche de RS (pour la mise en garde sur la queue de distribution) ----
tranches_rs <- pf_2014[, .N, by = .(tranche_rs = cut(pct_rs_12, breaks = c(0, 25, 50, 75, 100)))]
message("Effectifs par tranche de % résidences secondaires :")
print(tranches_rs)

# Focus population (en log, très asymétrique en niveau) ----
fig_scatter_pop_log <- ggplot(pf_2014, aes(x = log_pop_tot_12)) +
  geom_point(aes(y = th_com_vote), alpha = 0.05, colour = "steelblue", size = 0.5) +
  geom_smooth(aes(y = th_com_vote), method = "loess", colour = "steelblue", se = FALSE) +
  geom_point(aes(y = tfpb_com_vote), alpha = 0.05, colour = "firebrick", size = 0.5) +
  geom_smooth(aes(y = tfpb_com_vote), method = "loess", colour = "firebrick", se = FALSE) +
  labs(x = "log(population, 2012)", y = "Taux (2014)",
       title = "TH (bleu) vs TFPB (rouge) selon log(population)") +
  theme_couche2

ggsave(file.path(stats_out, "fig_scatter_log_pop_tot_12.png"), fig_scatter_pop_log, width = 9, height = 5.5, dpi = 300)
print(fig_scatter_pop_log)

# TH vs TFB (portée depuis build_stats_desc.R) : corrélation initiale entre les 2 taxes ----
scatter_th_tfb <- ggplot(pf_2014[!is.na(th_com_vote) & !is.na(tfpb_com_vote)],
                         aes(x = th_com_vote, y = tfpb_com_vote)) +
  geom_point(alpha = 0.2, size = 0.5, colour = "#2C3E50") +
  geom_smooth(method = "lm", colour = "#E74C3C", se = TRUE) +
  labs(title = "Taux TH vs taux TFB communal (2014)",
       subtitle = "Corrélation initiale avant réforme",
       x = "Taux TH commune (%)", y = "Taux TFB commune (%)") +
  theme_couche2
ggsave(file.path(stats_out, "scatter_th_tfb.png"), scatter_th_tfb, width = 8, height = 5, dpi = 300)

# =============================================================================
# 3. TABLE DE CORRELATIONS (synthèse, covariate vs TH/TFPB) ----
# =============================================================================

scan_complet <- function(var_cov, var_cible, data) {
  x <- data[[var_cov]]
  y <- data[[var_cible]]
  ok <- !is.na(x) & !is.na(y)
  pearson_brut <- cor(x[ok], y[ok])
  peut_log <- all(x[ok] > 0, na.rm = TRUE)
  pearson_log <- if (peut_log) cor(log(x[ok]), y[ok]) else NA_real_
  spearman <- cor(x[ok], y[ok], method = "spearman")
  data.table(variable = var_cov, cible = var_cible,
             pearson_brut = round(pearson_brut, 3),
             pearson_log  = round(pearson_log, 3),
             spearman     = round(spearman, 3),
             n_obs        = sum(ok))
}

resultats_th        <- rbindlist(lapply(covariables_test, scan_complet, var_cible = "th_com_vote",    data = pf_2014))
resultats_tfpb      <- rbindlist(lapply(covariables_test, scan_complet, var_cible = "tfpb_com_vote",  data = pf_2014))
resultats_th_epci   <- rbindlist(lapply(covariables_test, scan_complet, var_cible = "th_epci_vote",   data = pf_2014))
resultats_tfpb_epci <- rbindlist(lapply(covariables_test, scan_complet, var_cible = "tfpb_epci_vote", data = pf_2014))

comparaison <- Reduce(function(a, b) merge(a, b, by = "variable"), list(
  resultats_th[,        .(variable, spearman_th_com    = spearman, n_th_com    = n_obs)],
  resultats_tfpb[,      .(variable, spearman_tfpb_com  = spearman, n_tfpb_com  = n_obs)],
  resultats_th_epci[,   .(variable, spearman_th_epci   = spearman, n_th_epci   = n_obs)],
  resultats_tfpb_epci[, .(variable, spearman_tfpb_epci = spearman, n_tfpb_epci = n_obs)]
))
comparaison[, ecart_th   := round(abs(spearman_th_com)   - abs(spearman_th_epci),   3)]
comparaison[, ecart_tfpb := round(abs(spearman_tfpb_com) - abs(spearman_tfpb_epci), 3)]
comparaison <- comparaison[order(-abs(ecart_th))]

message("Comparaison des corrélations (Spearman) commune vs EPCI, TH et TFPB, par covariable :")
print(comparaison)

fwrite(comparaison, file.path(stats_out, "table_comparaison_correlations.csv"))

# =============================================================================
# 4. MATRICE DE CORRELATION ENTRE COVARIATES (colinéarité) ----
# =============================================================================
# Contrairement à la section 3 (chaque covariable vs TH/TFPB séparément),
# on regarde ici les covariates ENTRE ELLES, pour repérer les paires
# redondantes (corrélées par construction, ex. pct_rp_12 et pct_rs_12).
# Portée depuis analyse_covariates_TH.R (ex build_th_cov.R), section 4.

vars_corr_matrice <- c("log_pop_tot_12", "med_nv_13", "txcho_12", "pct_rs_12",
                       "pct_vac_12", "pct_rp_12", "pct_men_coupsenf_12",
                       "nb_hotel_15", "nb_camping_15",
                       "th_com_vote", "tfpb_com_vote", "th_epci_vote", "tfpb_epci_vote")

mat_cor <- cor(pf_2014[, ..vars_corr_matrice],
               use = "pairwise.complete.obs", method = "spearman")

# corrplot() dessine directement sur un périphérique graphique (pas un objet
# ggplot) -- on l'enregistre donc via png()/dev.off(), pas ggsave()
png(file.path(stats_out, "fig_matrice_correlation.png"), width = 900, height = 900, res = 150)
corrplot(mat_cor, method = "color", type = "upper",
         tl.col = "black", tl.srt = 45, addCoef.col = "black",
         number.cex = 0.6, diag = FALSE)
dev.off()

message("Matrice de corrélation entre covariates sauvegardée.")
# attention à la redondance de certaines variables (ex. pct_rp_12 vs pct_rs_12,
# corrélées par construction puisque ce sont des parts qui somment à ~100%)

message("Screening covariates terminé : distributions, nuages de points, ",
        "corrélations (vs TH/TFPB) et matrice de colinéarité sauvegardés dans ",
        stats_out)