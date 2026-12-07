# build_stats_poids_taxes.R ----
# Poids relatif TH / TFPB / CFE dans les recettes des 3 taxes, par taille de
# commune et dans le temps ; puis reproduction du Graphique 1 de la note IPP
# (répartition des taxes locales par bénéficiaire, 2017).
#
# Variables produit utilisées :
#   TH   : h13   (TH commune, produit réel)   / h33   (TH EPCI)
#   TFPB : e13   (TFPB commune, produit réel) / e33   (TFPB EPCI)
#   TFNB : b13   (TFNB commune, produit réel) / b33   (TFNB EPCI)
#   CFE  : p13 (commune) + p33_1/p33_2/p33_3 (EPCI, selon régime fiscal
#          fiscalité additionnelle / FPU / FPE zone éolienne) -- la CFE des
#          grandes villes est presque toujours perçue par leur EPCI en FPU
#          (p33_2), pas par la commune elle-même (p13 = 0 dans ce cas).
#   CVAE : CVAECOM (commune) / CVAEGFP (EPCI, "GFP" = groupement à fiscalité propre)
#   TEOM : F13 = produit TOTAL sur le territoire de la commune (toutes zones),
#          à ventiler par TEOMBENEF (C = commune, I = EPCI, S = syndicat,
#          P = EPCI pour compte du syndicat).
# Codes vérifiés dans trace_rei_complet_2020.xlsx (Descriptif_REI_2020).

library(here)
library(data.table)
library(arrow)
library(ggplot2)

final    <- here("data", "final")
stats_poids_taxes <- here("output", "stats_poids_taxes")
dir.create(stats_poids_taxes, showWarnings = FALSE)

panel_final <- as.data.table(read_parquet(file.path(final, "panel_final")))

pf <- panel_final[redistrictee == 0]

# --- Classes de taille (rappel) ----
pf[, pop_num := as.numeric(pop_tot_12)]
pf[, taille  := fcase(
  pop_num <  1000,                       "Moins de 1 000 hab.",
  pop_num >= 1000  & pop_num <  3000,    "1 000 – 3 000 hab.",
  pop_num >= 3000  & pop_num <  5000,    "3 000 – 5 000 hab.",
  pop_num >= 5000  & pop_num <  20000,   "5 000 – 20 000 hab.",
  pop_num >= 20000 & pop_num <  100000,  "20 000 – 100 000 hab.",
  pop_num >= 100000,                     "Plus de 100 000 hab.",
  default = NA_character_
)]

# =============================================================================
# Partie A : poids relatif TH / TFPB / CFE, par taille et dans le temps ----
# =============================================================================

pf[, produit_th   := as.numeric(h13)]
pf[, produit_tfpb := as.numeric(e13)]
pf[, produit_cfe  := fcoalesce(as.numeric(p13),   0) +
     fcoalesce(as.numeric(p33_1), 0) +
     fcoalesce(as.numeric(p33_2), 0) +
     fcoalesce(as.numeric(p33_3), 0)]

# --- Guard : vérifier que produit_cfe n'est plus nul pour les grandes villes ----
verif_cfe <- pf[annee == 2014][order(-pop_num)][1:10, .(idcom, pop_num, produit_cfe)]
message("Vérification produit_cfe pour les 10 plus grandes communes (2014) :")
print(verif_cfe)
if (any(verif_cfe$produit_cfe == 0)) {
  warning("Au moins une grande commune a un produit_cfe nul -- vérifier si un ",
          "autre régime EPCI (ex. p32_1 fiscalité additionnelle) n'a pas été oublié.")
}

pf[, produit_total_3taxes := produit_th + produit_tfpb + produit_cfe]

pf[, part_th   := produit_th   / produit_total_3taxes]
pf[, part_tfpb := produit_tfpb / produit_total_3taxes]
pf[, part_cfe  := produit_cfe  / produit_total_3taxes]

# --- Guard : parts hors [0,1] ou produit_total nul/négatif ----
n_pb <- pf[!is.na(produit_total_3taxes) & (produit_total_3taxes <= 0 |
                                             part_th < 0 | part_th > 1 | part_tfpb < 0 | part_tfpb > 1 |
                                             part_cfe < 0 | part_cfe > 1), .N]
message(sprintf("Lignes avec parts hors [0,1] ou produit total <= 0 : %d", n_pb))

parts_long <- pf[!is.na(part_th) & !is.na(taille) & produit_total_3taxes > 0,
                 .(part_th   = mean(part_th,   na.rm = TRUE),
                   part_tfpb = mean(part_tfpb, na.rm = TRUE),
                   part_cfe  = mean(part_cfe,  na.rm = TRUE)),
                 by = .(annee, taille)]

ordre_legende_taille <- c("Moins de 1 000 hab.", "1 000 – 3 000 hab.", "3 000 – 5 000 hab.",
                          "5 000 – 20 000 hab.", "20 000 – 100 000 hab.", "Plus de 100 000 hab.")
parts_long[, taille := factor(taille, levels = ordre_legende_taille)]

parts_melted <- melt(parts_long, id.vars = c("annee", "taille"),
                     variable.name = "taxe", value.name = "part")

fig_poids_taxes <- ggplot(parts_melted, aes(x = annee, y = part, fill = taxe)) +
  geom_area(position = "stack") +
  facet_wrap(~taille) +
  scale_y_continuous(labels = scales::percent_format()) +
  scale_fill_manual(values = c("part_th" = "#F8766D", "part_tfpb" = "#00BA38", "part_cfe" = "#619CFF"),
                    labels = c("TH", "TFPB", "CFE"), name = "Taxe") +
  labs(x = "Année", y = "Part dans les recettes des 3 taxes",
       caption = "Poids relatif de la TH, TFPB et CFE selon la taille des communes") +
  theme_grey() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        plot.caption = element_text(size = 8, hjust = 0))

ggsave(file.path(stats_poids_taxes, "fig_poids_th_tfpb_cfe.png"), fig_poids_taxes, width = 10, height = 6.5, dpi = 300)
print(fig_poids_taxes)

synthese_poids <- pf[!is.na(part_th) & !is.na(taille) & produit_total_3taxes > 0,
                     .(part_th_moy   = mean(part_th,   na.rm = TRUE),
                       part_tfpb_moy = mean(part_tfpb, na.rm = TRUE),
                       part_cfe_moy  = mean(part_cfe,  na.rm = TRUE)),
                     by = taille][order(taille)]
message("Poids moyen TH/TFPB/CFE sur toute la période, par taille de commune :")
print(synthese_poids)

message("Partie A -- poids des 3 taxes : terminée.")

# =============================================================================
# Partie B : Graphique 1 (reproduction) -- répartition des taxes locales par
# bénéficiaire, année 2017 (note IPP, Taugourdeau & Berland, 2022) ----
# =============================================================================
#
# Composition retenue par la note IPP :
#   Communes : TH, TFPB, TFNB, CET (= CFE + CVAE)
#   EPCI     : TH, TFPB, TFNB, CET (= CFE + CVAE), TEOM
#
# TEOM : S (syndicats) est exclu du graphique, comme l'IPP qui ne présente que
# Communes / EPCI. I + P (EPCI, y compris pour compte de syndicat) = TEOM EPCI.
#
# Filtre grandes villes : ≥100 000 hab. exclues, cohérent avec le reste du
# pipeline (contrairement à l'IPP qui n'exclut que Paris). Pour coller
# exactement à l'original, remplacer par : idcom != "75056".
#
# On repart de `pf` (déjà filtré redistrictee/communes mortes, avec pop_num
# déjà calculé), pas de `panel_final`.

pf_2017 <- pf[annee == 2017 & pop_num < 100000]

# --- Produits communaux ----
pf_2017[, th_com   := fcoalesce(as.numeric(h13), 0)]
pf_2017[, tfpb_com := fcoalesce(as.numeric(e13), 0)]
pf_2017[, tfnb_com := fcoalesce(as.numeric(b13), 0)]
pf_2017[, cfe_com  := fcoalesce(as.numeric(p13), 0)]
pf_2017[, cvae_com := fcoalesce(as.numeric(cvaecom), 0)]
pf_2017[, cet_com  := cfe_com + cvae_com]

# --- Produits EPCI ----
pf_2017[, th_epci   := fcoalesce(as.numeric(h33), 0)]
pf_2017[, tfpb_epci := fcoalesce(as.numeric(e33), 0)]
pf_2017[, tfnb_epci := fcoalesce(as.numeric(b33), 0)]
pf_2017[, cfe_epci  := fcoalesce(as.numeric(p33_1), 0) +
          fcoalesce(as.numeric(p33_2), 0) +
          fcoalesce(as.numeric(p33_3), 0)]
pf_2017[, cvae_epci := fcoalesce(as.numeric(cvaegfp), 0)]
pf_2017[, cet_epci  := cfe_epci + cvae_epci]

# --- TEOM 2017 : pas de variable consolidée cette année-là -- reconstruction
# par somme des tranches de taux (plein + 5 taux réduits A-E), ventilée par
# teombenef ----
pf_2017[, teom_total := fcoalesce(as.numeric(f23), 0) + fcoalesce(as.numeric(f33), 0) +
          fcoalesce(as.numeric(f43), 0) + fcoalesce(as.numeric(f53), 0) +
          fcoalesce(as.numeric(f63), 0) + fcoalesce(as.numeric(f83), 0)]
pf_2017[, teom_com  := fifelse(teombenef == "C", teom_total, 0)]
pf_2017[, teom_epci := fifelse(teombenef %in% c("I", "P"), teom_total, 0)]

# --- Guard : sommes nulles ou négatives ----
tot_com  <- pf_2017[, sum(th_com + tfpb_com + tfnb_com + cet_com + teom_com, na.rm = TRUE)]
tot_epci <- pf_2017[, sum(th_epci + tfpb_epci + tfnb_epci + cet_epci + teom_epci, na.rm = TRUE)]
message(sprintf("Total produits communes 2017 : %.0f euros", tot_com))
message(sprintf("Total produits EPCI 2017 : %.0f euros", tot_epci))
if (tot_com <= 0 || tot_epci <= 0) {
  stop("Somme des produits nulle ou négative -- vérifier les codes REI utilisés ci-dessus.")
}

# --- Guard : part des syndicats (S) exclue -- vérifier qu'elle reste marginale ----
teom_syndicats <- pf_2017[teombenef == "S", sum(teom_total, na.rm = TRUE)]
teom_total_national <- pf_2017[, sum(teom_total, na.rm = TRUE)]
message(sprintf("Part de la TEOM perçue par des syndicats (exclue du graphique) : %.1f%%",
                100 * teom_syndicats / teom_total_national))

# --- Agrégation nationale et mise en forme longue ----
repartition_communes <- data.table(
  collectivite = "Communes",
  taxe  = c("TH", "TFPB", "TFNB", "CET"),
  total = c(pf_2017[, sum(th_com, na.rm = TRUE)],
            pf_2017[, sum(tfpb_com, na.rm = TRUE)],
            pf_2017[, sum(tfnb_com, na.rm = TRUE)],
            pf_2017[, sum(cet_com, na.rm = TRUE)])
)

repartition_epci <- data.table(
  collectivite = "EPCI",
  taxe  = c("TH", "TFPB", "TFNB", "CET", "TEOM"),
  total = c(pf_2017[, sum(th_epci, na.rm = TRUE)],
            pf_2017[, sum(tfpb_epci, na.rm = TRUE)],
            pf_2017[, sum(tfnb_epci, na.rm = TRUE)],
            pf_2017[, sum(cet_epci, na.rm = TRUE)],
            pf_2017[, sum(teom_epci, na.rm = TRUE)])
)

repartition_taxes <- rbind(repartition_communes, repartition_epci)
repartition_taxes[, part := total / sum(total), by = collectivite]

message("Répartition des taxes par bénéficiaire, 2017 :")
print(repartition_taxes[, .(collectivite, taxe, part = scales::percent(part, accuracy = 0.1))])

