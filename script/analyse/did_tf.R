# did_tf.R ----
# Réplication de la stratégie DiD sur la TFPB, panel étendu 2014-2022.
# TH exclue de cette extension : gel légal des taux 2020-2022, puis
# restriction aux résidences secondaires/logements vacants à partir de 2023
# -- plus de variation exploitable pour le groupe traité sur cette période.
# TF reste pertinente sur toute la période. ATTENTION : utilise
# tf_com_vote_net (neutralisé du transfert départemental E42, effectif à
# partir de 2021), pas tf_com_vote brut, pour ne pas capter un saut de
# niveau purement comptable comme un effet de la réforme TH.
#
# Input  : data/final/panel_analyse.parquet
# Output : résultats imprimés (etable/print), à transférer en annexe

# 0. SETUP ----
library(here); library(data.table); library(arrow); library(fixest); library(stargazer)

final   <- here("data", "final")
out_did <- here("output", "did")
dir.create(out_did, recursive = TRUE, showWarnings = FALSE)

# 1. CONSTRUCTION DE L'ECHANTILLON, PANEL ETENDU ----
pf_tf <- as.data.table(read_parquet(file.path(final, "panel_analyse")))

# Reconstruction de D (absente de panel_analyse.parquet lui-même, calculée
# à la volée dans did_brice.R -- à refaire ici puisque ce script est séparé)
pf_tf[, D := fcase(
  pct_rs_12 <  1,  1L,
  pct_rs_12 >  40, 0L,
  default = NA_integer_
)]

pf_tf <- pf_tf[annee %in% 2014:2022 & !is.na(D)]
pf_tf[, Tt  := as.integer(annee >= 2017)]
pf_tf[, Dit := D * Tt]

cat("=== Effectifs des groupes, panel étendu (2017) ===\n")
print(pf_tf[annee == 2017, .N, by = D])

# Vérification couverture tf_com_vote_net sur toute la période
pf_tf[, .(na_net = sum(is.na(tf_com_vote_net))), by = annee][order(annee)]

# 2. SPECIFICATIONS : ols / twfe / twfe_ctrl ----

## 2a. OLS sans covariables ----
ols_e12_ext <- lm(tf_com_vote_net ~ D + Tt + Dit, data = pf_tf)
ols_e32_ext <- lm(tf_epci_vote    ~ D + Tt + Dit, data = pf_tf)  # EPCI non affecté par E42, pas de version _net nécessaire

stargazer(ols_e12_ext, ols_e32_ext, type = "text",
          title = "TF, panel étendu 2014-2022, OLS sans covariables",
          column.labels = c("E12 (net)", "E32"))

## 2b. TWFE sans contrôle ----
twfe_e12_ext <- feols(tf_com_vote_net ~ Dit | idcom + annee, data = pf_tf, cluster = ~idcom)
twfe_e32_ext <- feols(tf_epci_vote    ~ Dit | idcom + annee, data = pf_tf, cluster = ~idcom)

cat("=== TF, panel étendu, TWFE sans contrôle ===\n")
etable(twfe_e12_ext, twfe_e32_ext)

# e42 est-il vraiment constant après 2020, ou évolue-t-il chaque année ?
pf_tf[annee %in% 2020:2022, .(e42_moy = mean(as.numeric(e42), na.rm = TRUE)), by = annee][order(annee)]

# Sur un échantillon de communes précis, e42 change-t-il d'une année à l'autre ?
pf_tf[idcom %in% sample(unique(pf_tf$idcom), 5) & annee %in% 2020:2022,
      .(idcom, annee, e42 = as.numeric(e42))][order(idcom, annee)]

## 2c. TWFE avec contrôle mvtepci_reel ----
twfe_e12_ext_ctrl <- feols(tf_com_vote_net ~ Dit + i(annees_depuis_mvt_reel, ref = -1) | idcom + annee,
                           data = pf_tf, cluster = ~idcom)
twfe_e32_ext_ctrl <- feols(tf_epci_vote    ~ Dit + i(annees_depuis_mvt_reel, ref = -1) | idcom + annee,
                           data = pf_tf, cluster = ~idcom)

cat("\n=== TF, panel étendu : twfe vs twfe_ctrl ===\n")
etable(twfe_e12_ext, twfe_e12_ext_ctrl, keep_raw = "Dit")
cat("\n")
etable(twfe_e32_ext, twfe_e32_ext_ctrl, keep_raw = "Dit")

comparaison_ext <- data.table(
  variable       = c("E12 (net, étendu)", "E32 (étendu)"),
  coef_twfe      = c(coef(twfe_e12_ext)["Dit"], coef(twfe_e32_ext)["Dit"]),
  coef_twfe_ctrl = c(coef(twfe_e12_ext_ctrl)["Dit"], coef(twfe_e32_ext_ctrl)["Dit"])
)
comparaison_ext[, pct_reduction := round(100 * (1 - abs(coef_twfe_ctrl) / abs(coef_twfe)), 1)]
cat("\n=== Synthèse, panel étendu ===\n")
print(comparaison_ext)

# 3. EVENT STUDY, PANEL ETENDU (référence 2016) ----
event_e12_ext      <- feols(tf_com_vote_net ~ i(annee, D, ref = 2016) | idcom + annee, data = pf_tf, cluster = ~idcom)
event_e32_ext      <- feols(tf_epci_vote    ~ i(annee, D, ref = 2016) | idcom + annee, data = pf_tf, cluster = ~idcom)
event_e12_ext_ctrl <- feols(tf_com_vote_net ~ i(annee, D, ref = 2016) + i(annees_depuis_mvt_reel, ref = -1) | idcom + annee, data = pf_tf, cluster = ~idcom)
event_e32_ext_ctrl <- feols(tf_epci_vote    ~ i(annee, D, ref = 2016) + i(annees_depuis_mvt_reel, ref = -1) | idcom + annee, data = pf_tf, cluster = ~idcom)

cat("=== Event study E12 (net), panel étendu ===\n")
etable(event_e12_ext, event_e12_ext_ctrl, keep_raw = "annee")
cat("\n=== Event study E32, panel étendu ===\n")
etable(event_e32_ext, event_e32_ext_ctrl, keep_raw = "annee")

message("\n=== Pipeline TF panel étendu terminé. ===")
