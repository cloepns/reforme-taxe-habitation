# build_panel_analyse.R ----
# Prépare une version allégée de panel_final, filtrée (redistrictee==0) et
# restreinte aux colonnes utiles pour l'analyse DiD/stats descriptives.
# A relancer uniquement si panel_final.parquet change ou si besoin dajout de variables
# Input  : data/final/panel_final.parquet
# Output : data/final/panel_analyse.parquet

library(here)
library(data.table)
library(arrow)

final <- here("data", "final")

colonnes_utiles <- c(
  # --- identifiants / structure panel ---
  "idcom", "annee", "redistrictee",
  
  # --- taux fiscaux (déjà présents) ---
  "h12vote", "h12", "h32vote", "h32", "th_com_vote", "th_epci_vote", "bloc_vote",
  "e12vote", "e12", "e32vote", "e32", "e42",
  "tf_com_vote", "tf_epci_vote", "tf_com_vote_net", "bloc_vote_tf", "bloc_vote_tf_brut",
  
  # --- population totale et structure par âge (millésime 2012) ---
  "pop_tot_12",
  "pop_0014_12", "pop_1529_12", "pop_3044_12", "pop_4559_12",
  "pop_6074_12", "pop_7589_12", "pop_90p_12",
  "pct_0014_12", "pct_1529_12", "pct_3044_12", "pct_4559_12",
  "pct_6074_12", "pct_7589_12", "pct_90p_12",
  
  # --- ménages (millésime 2012) ---
  "nb_men_12", "men_seul_12", "men_coupsenf_12", "men_coupaenf_12", "men_mono_12",
  "pct_men_seul_12", "pct_men_coupsenf_12", "pct_men_coupaenf_12", "pct_men_mono_12",
  
  # --- logement (millésime 2012) ---
  "nb_log_12", "nb_rp_12", "nb_rs_12", "nb_vac_12",
  "pct_rp_12", "pct_rs_12", "pct_vac_12",
  
  # --- revenu médian (millésime 2013) ---
  "med_nv_13",
  
  # --- tourisme (millésime 2015) ---
  "nb_hotel_15", "nb_ch_hotel_15", "nb_camping_15", "nb_emp_camp_15",
  
  # --- chômage (millésime 2012, niveau département) ---
  "txcho_12"
)

panel_final <- as.data.table(read_parquet(file.path(final, "panel_final"),
                                          col_select = all_of(colonnes_utiles)))
pf <- panel_final[redistrictee == 0 & annee <= 2024 ]

write_parquet(pf, file.path(final, "panel_analyse"))
message(sprintf("panel_analyse.parquet écrit : %d lignes, %d communes uniques.",
                nrow(pf), uniqueN(pf$idcom)))
# 33 474 com uniques redis=0 comme panel_final