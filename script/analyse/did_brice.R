# did_final.R ----
# Réplication de Brice Berland avec contrôle du bruit institutionnel
# (mvtepci_reel), dans l'ordre logique d'un DiD : échantillon -> balance ->
# spécification principale -> event study -> robustesse.
#
# Convention de nommage : ols / ols_ctrl / twfe / twfe_ctrl / event / event_ctrl
#
# Input  : data/final/panel_analyse.parquet
# Output : résultats imprimés (etable/print), à transférer en tables/annexes

# 0. SETUP ----
library(here)
library(data.table)
library(arrow)
library(fixest)
library(car)
library(stargazer)
library(ggplot2)
library(broom)
library(stringr)

final <- here("data", "final")
out_did <- here("output", "did")
dir.create(out_did, recursive = TRUE, showWarnings = FALSE)

pf <- as.data.table(read_parquet(file.path(final, "panel_analyse")))

# 1. CONSTRUCTION DE L'ECHANTILLON ----
# Groupes de Brice : traité (RS<1%), contrôle (RS>40%), période 2014-2020

pf[, D := fcase(pct_rs_12 < 1, 1L, pct_rs_12 > 40, 0L, default = NA_integer_)]
pf_brice <- pf[annee %in% 2014:2020 & !is.na(D)]

pf_brice[, Tt  := as.integer(annee >= 2017)]  # =1 si après 2017, 0 sinon
pf_brice[, Dit := D * Tt]                     # statut de traitement courant, D_{i,t}
# 0 pour les contrôles ; 0 pour D=1 en pré-réforme (Tt=0) ; 1 pour D=1 en post-réforme

table.D.sharp <- as.matrix(table(pf_brice[annee == 2017, D]))
cat("=== Effectifs des groupes (2017) ===\n")
print(table.D.sharp)
cat("Comparaison avec Brice (Treated=3521, Control=2260)\n")
# D=0 : 2253, D=1 : 3610

# 2. STATISTIQUES DESCRIPTIVES ET BALANCE ----
# A faire AVANT tout résultat de régression (Table 1 façon Brice, section 4).

## 2a. Balance des covariables observables ----
# Sert d'argument pour rendre crédible l'hypothèse de tendances parallèles,
# pas une preuve en soi.

vars_balance <- c(
  "pop_tot_12",
  "pop_0014_12", "pop_1529_12", "pop_3044_12", "pop_4559_12",
  "pop_6074_12", "pop_7589_12", "pop_90p_12",
  "pct_0014_12", "pct_1529_12", "pct_3044_12", "pct_4559_12",
  "pct_6074_12", "pct_7589_12", "pct_90p_12",
  "nb_men_12", "men_seul_12", "men_coupsenf_12", "men_coupaenf_12", "men_mono_12",
  "pct_men_seul_12", "pct_men_coupsenf_12", "pct_men_coupaenf_12", "pct_men_mono_12",
  "med_nv_13",
  "pct_rp_12", "pct_rs_12", "pct_vac_12",
  "txcho_12"
)

labels_balance <- c(
  pop_tot_12 = "Population totale", pop_0014_12 = "Pop. 0-14 ans", pop_1529_12 = "Pop. 15-29 ans",
  pop_3044_12 = "Pop. 30-44 ans", pop_4559_12 = "Pop. 45-59 ans", pop_6074_12 = "Pop. 60-74 ans",
  pop_7589_12 = "Pop. 75-89 ans", pop_90p_12 = "Pop. 90 ans et +", pct_0014_12 = "% 0-14 ans",
  pct_1529_12 = "% 15-29 ans", pct_3044_12 = "% 30-44 ans", pct_4559_12 = "% 45-59 ans",
  pct_6074_12 = "% 60-74 ans", pct_7589_12 = "% 75-89 ans", pct_90p_12 = "% 90 ans et +",
  nb_men_12 = "Nombre de ménages", men_seul_12 = "Ménages seuls", men_coupsenf_12 = "Couples sans enfant",
  men_coupaenf_12 = "Couples avec enfant(s)", men_mono_12 = "Familles monoparentales",
  pct_men_seul_12 = "% ménages seuls", pct_men_coupsenf_12 = "% couples sans enfant",
  pct_men_coupaenf_12 = "% couples avec enfant(s)", pct_men_mono_12 = "% monoparentales",
  med_nv_13 = "Médiane niveau de vie (€)", pct_rp_12 = "% résidences principales",
  pct_rs_12 = "% résidences secondaires", pct_vac_12 = "% logements vacants",
  txcho_12 = "Taux de chômage (%)"
)

table1_long <- rbindlist(lapply(vars_balance, function(v) {
  pf[annee == 2017 & !is.na(D), .(
    variable = labels_balance[[v]], n = .N,
    mean = round(mean(get(v), na.rm = TRUE), 1), sd = round(sd(get(v), na.rm = TRUE), 1),
    min = round(min(get(v), na.rm = TRUE), 1), max = round(max(get(v), na.rm = TRUE), 1)
  ), by = D]
}))

table1_control   <- table1_long[D == 0][, .(variable, n_c = n, mean_c = mean, sd_c = sd, min_c = min, max_c = max)]
table1_treatment <- table1_long[D == 1][, .(variable, n_t = n, mean_t = mean, sd_t = sd, min_t = min, max_t = max)]
table1_wide <- merge(table1_control, table1_treatment, by = "variable", sort = FALSE)
setcolorder(table1_wide, "variable")

cat("=== Table 1 : Descriptive statistics for the treatment and control groups ===\n")
print(table1_wide)
# groupes balancés, attention pas le même N

## 2.b Tendances : traité vs controle -----
tendances_h12 <- pf_brice[, .(moy = mean(th_com_vote, na.rm = TRUE)), by = .(annee, D)]
tendances_h32 <- pf_brice[, .(moy = mean(th_epci_vote, na.rm = TRUE)), by = .(annee, D)]

tendances_h12[, groupe := fifelse(D == 1, "Traité (RS<1%)", "Contrôle (RS>40%)")]
tendances_h32[, groupe := fifelse(D == 1, "Traité (RS<1%)", "Contrôle (RS>40%)")]

fig_tendances_h12 <- ggplot(tendances_h12, aes(x = annee, y = moy, colour = groupe)) +
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  geom_vline(xintercept = 2017, linetype = "dashed", colour = "firebrick") +
  scale_x_continuous(breaks = 2014:2020) +
  labs(x = "Année", y = "Taux communal de TH (moyenne)",
       title = "Tendances brutes H12 : traité vs contrôle", colour = NULL) +
  theme_minimal()

fig_tendances_h32 <- ggplot(tendances_h32, aes(x = annee, y = moy, colour = groupe)) +
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  geom_vline(xintercept = 2017, linetype = "dashed", colour = "firebrick") +
  scale_x_continuous(breaks = 2014:2020) +
  labs(x = "Année", y = "Taux intercommunal de TH (moyenne)",
       title = "Tendances brutes H32 : traité vs contrôle", colour = NULL) +
  theme_minimal()

print(fig_tendances_h12)
print(fig_tendances_h32)

ggsave(file.path(out_did, "fig_tendances_h12.png"), fig_tendances_h12, width = 9, height = 6, dpi = 300)
ggsave(file.path(out_did, "fig_tendances_h32.png"), fig_tendances_h32, width = 9, height = 6, dpi = 300)

#tf
tendances_e12 <- pf_brice[, .(moy = mean(tf_com_vote, na.rm = TRUE)), by = .(annee, D)]
tendances_e32 <- pf_brice[, .(moy = mean(tf_epci_vote, na.rm = TRUE)), by = .(annee, D)]

tendances_e12[, groupe := fifelse(D == 1, "Traité (RS<1%)", "Contrôle (RS>40%)")]
tendances_e32[, groupe := fifelse(D == 1, "Traité (RS<1%)", "Contrôle (RS>40%)")]

fig_tendances_e12 <- ggplot(tendances_e12, aes(x = annee, y = moy, colour = groupe)) +
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  geom_vline(xintercept = 2017, linetype = "dashed", colour = "firebrick") +
  scale_x_continuous(breaks = 2014:2020) +
  labs(x = "Année", y = "Taux communal de TFPB (moyenne)",
       title = "Tendances brutes E12 : traité vs contrôle", colour = NULL) +
  theme_minimal()

fig_tendances_e32 <- ggplot(tendances_e32, aes(x = annee, y = moy, colour = groupe)) +
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  geom_vline(xintercept = 2017, linetype = "dashed", colour = "firebrick") +
  scale_x_continuous(breaks = 2014:2020) +
  labs(x = "Année", y = "Taux intercommunal de TFPB (moyenne)",
       title = "Tendances brutes E32 : traité vs contrôle", colour = NULL) +
  theme_minimal()

print(fig_tendances_e12)
print(fig_tendances_e32)
ggsave(file.path(out_did, "fig_tendances_e12.png"), fig_tendances_e12, width = 9, height = 6, dpi = 300)
ggsave(file.path(out_did, "fig_tendances_e32.png"), fig_tendances_e32, width = 9, height = 6, dpi = 300)


# 3. SPECIFICATIONS : ols / ols_ctrl / twfe / twfe_ctrl ----

## 3a. OLS sans covariables ----
ols_h12 <- lm(th_com_vote  ~ D + Tt + Dit, data = pf_brice)
ols_h32 <- lm(th_epci_vote ~ D + Tt + Dit, data = pf_brice)
ols_e12 <- lm(tf_com_vote  ~ D + Tt + Dit, data = pf_brice)
ols_e32 <- lm(tf_epci_vote ~ D + Tt + Dit, data = pf_brice) # tf_com_vote_net à privilégier si annee>=2021

stargazer(ols_h12, ols_h32, ols_e12, ols_e32,
          type = "text", title = "Results using OLS estimator",
          column.labels = c("H12", "H32", "E12", "E32"),
          covariate.labels = c("treated (D)", "time (Tt)", "did (Dit)"))

## 3b. OLS avec covariables ----
cols_a_verifier <- c("pop_tot_12", "txcho_12")
na_check <- pf_brice[, lapply(.SD, function(x) sum(is.na(x))), .SDcols = cols_a_verifier]
print(na_check)
# NA med_nv_13 : 6510 sur 41 000 lignes, perte de 16% de l'échantillon -> on
# préfère txcho_12 (0 NA) à med_nv_13 pour ne pas changer l'échantillon.

ols_h12_ctrl <- lm(th_com_vote  ~ D + Tt + Dit + pop_tot_12 + txcho_12, data = pf_brice)
ols_h32_ctrl <- lm(th_epci_vote ~ D + Tt + Dit + pop_tot_12 + txcho_12, data = pf_brice)
ols_e12_ctrl <- lm(tf_com_vote  ~ D + Tt + Dit + pop_tot_12 + txcho_12, data = pf_brice)
ols_e32_ctrl <- lm(tf_epci_vote ~ D + Tt + Dit + pop_tot_12 + txcho_12, data = pf_brice)

stargazer(ols_h12_ctrl, ols_h32_ctrl, ols_e12_ctrl, ols_e32_ctrl,
          type = "text", title = "Results using OLS estimator with control variables")

## 3c. TWFE ----
twfe_h12 <- feols(th_com_vote  ~ Dit | idcom + annee, data = pf_brice, cluster = ~idcom)
twfe_h32 <- feols(th_epci_vote ~ Dit | idcom + annee, data = pf_brice, cluster = ~idcom)
twfe_e12 <- feols(tf_com_vote  ~ Dit | idcom + annee, data = pf_brice, cluster = ~idcom)
twfe_e32 <- feols(tf_epci_vote ~ Dit | idcom + annee, data = pf_brice, cluster = ~idcom)

etable(twfe_h12, twfe_h32, twfe_e12, twfe_e32, title = "Results using Fixed effects estimator")

# ANALYSE SPEC :
# COMPARAISON AVEC BRICE : TH ok mais TF devient sign chez lui en TWFE
# (e12=0.0061 vs -0,138*** ; e32=0.0203 vs -0,080***). Même coeff OLS/TWFE
# chez nous -> vérifié : niveaux tf_com_vote corrects (voir ci-dessous),
# écart documenté comme limite de réplication (TFPB peu mobile dans le temps :
# 43% des communes ne changent jamais leur taux sur 2014-2020).

pf_brice[annee %in% 2014:2016, .(moy = mean(tf_com_vote, na.rm = TRUE),
                                 min = min(tf_com_vote, na.rm = TRUE),
                                 max = max(tf_com_vote, na.rm = TRUE))]

pf_brice[, .(na_e12vote = sum(is.na(e12vote)), na_e12 = sum(is.na(e12)), n = .N), by = annee][order(annee)]

pf_brice[, .(delta = max(tf_com_vote, na.rm = TRUE) - min(tf_com_vote, na.rm = TRUE)), by = idcom][
  , .(pct_jamais_bouge = round(100 * mean(delta == 0, na.rm = TRUE), 1))
]

# OLS sans cov : H12/H32 très significatifs. R2 bas normal (le DiD isole un
# effet, ne cherche pas à tout expliquer). F-stat significative mais peu
# informative avec des milliers d'observations.
# OLS avec cov : covariables significatives, si ça n'améliore pas Dit c'est
# normal (cf. section 3d).

## 3d. Ajout du contrôle mvtepci_reel : twfe_ctrl ----
twfe_h12_ctrl <- feols(th_com_vote  ~ Dit + i(annees_depuis_mvt_reel, ref = -1) | idcom + annee,
                       data = pf_brice, cluster = ~idcom)
twfe_h32_ctrl <- feols(th_epci_vote ~ Dit + i(annees_depuis_mvt_reel, ref = -1) | idcom + annee,
                       data = pf_brice, cluster = ~idcom)

cat("=== H12 : twfe vs twfe_ctrl ===\n")
etable(twfe_h12, twfe_h12_ctrl, keep_raw = "Dit")
cat("\n=== H32 : twfe vs twfe_ctrl ===\n")
etable(twfe_h32, twfe_h32_ctrl, keep_raw = "Dit")

comparaison <- data.table(
  variable = c("H12 (communal)", "H32 (intercommunal)"),
  coef_twfe      = c(coef(twfe_h12)["Dit"], coef(twfe_h32)["Dit"]),
  coef_twfe_ctrl = c(coef(twfe_h12_ctrl)["Dit"], coef(twfe_h32_ctrl)["Dit"])
)
comparaison[, pct_reduction := round(100 * (1 - abs(coef_twfe_ctrl) / abs(coef_twfe)), 1)]
cat("\n=== Synthèse : ampleur de l'artefact mvtepci_reel ===\n")
print(comparaison)

## 3e. mvtepci_reel simple (flag année seule) vs event-time complet ----
twfe_h12_ctrl_simple <- feols(th_com_vote ~ Dit + mvtepci_reel | idcom + annee,
                              data = pf_brice, cluster = ~idcom)

cat("=== Comparaison à 3 : twfe / twfe_ctrl_simple (flag année) / twfe_ctrl (event-time) ===\n")
etable(twfe_h12, twfe_h12_ctrl_simple, twfe_h12_ctrl, keep_raw = "Dit")
# Le contrôle binaire simple (flag sur l'année exacte du mouvement) ne capte
# presque rien : l'essentiel du biais institutionnel ne vient pas de l'année
# du choc elle-même, mais de sa persistance dans les années suivantes.

# 4. EVENT STUDY : event / event_ctrl ----
# Equation 3 de Brice (section 7). Clustering spécifié directement dans
# feols() (pas seulement à l'affichage), pour que broom::tidy() reprenne les
# bonnes erreurs-types dans les graphiques.

event_h12 <- feols(th_com_vote  ~ i(annee, D, ref = 2016) | idcom + annee, data = pf_brice, cluster = ~idcom)
event_h32 <- feols(th_epci_vote ~ i(annee, D, ref = 2016) | idcom + annee, data = pf_brice, cluster = ~idcom)

event_h12_ctrl <- feols(
  th_com_vote ~ i(annee, D, ref = 2016) + i(annees_depuis_mvt_reel, ref = -1) | idcom + annee,
  data = pf_brice, cluster = ~idcom
)
event_h32_ctrl <- feols(
  th_epci_vote ~ i(annee, D, ref = 2016) + i(annees_depuis_mvt_reel, ref = -1) | idcom + annee,
  data = pf_brice, cluster = ~idcom
)

cat("=== Event study H12 ===\n")
etable(event_h12, event_h12_ctrl, keep_raw = "annee")
cat("\n=== Event study H32 ===\n")
etable(event_h32, event_h32_ctrl, keep_raw = "annee")

# L'ajout du contrôle event-time fait apparaître des coefficients pré-
# traitement faiblement significatifs (notamment H32, 2014/2015), alors que
# la spécification sans contrôle ne présente aucune pré-tendance. Pourrait
# résulter d'une contamination du contrôle lui-même, dont la modalité de
# référence mélange communes jamais traitées et pas-encore-traitées (cf.
# discussion Goodman-Bacon, section 3.2).

## Graphiques
extraire_event <- function(mod, label) {
  dt <- as.data.table(broom::tidy(mod, conf.int = TRUE))
  dt <- dt[grepl("^annee::", term)]
  dt[, annee_val := as.integer(str_extract(term, "[0-9]{4}"))]
  dt[, spec := label]
  dt
}

ev_h12 <- rbind(extraire_event(event_h12, "Sans contrôle"), extraire_event(event_h12_ctrl, "Contrôle"))
ev_h32 <- rbind(extraire_event(event_h32, "Sans contrôle"), extraire_event(event_h32_ctrl, "Contrôle"))

fig_event_h12 <- ggplot(ev_h12, aes(annee_val, estimate, colour = spec)) +
  geom_pointrange(aes(ymin = conf.low, ymax = conf.high), position = position_dodge(0.3)) +
  geom_hline(yintercept = 0, colour = "grey40") +
  geom_vline(xintercept = 2017, linetype = "dashed", colour = "firebrick") +
  labs(x = "Année", y = "Coefficient (réf. 2016)", title = "Event study H12", colour = NULL) +
  theme_minimal()

fig_event_h32 <- ggplot(ev_h32, aes(annee_val, estimate, colour = spec)) +
  geom_pointrange(aes(ymin = conf.low, ymax = conf.high), position = position_dodge(0.3)) +
  geom_hline(yintercept = 0, colour = "grey40") +
  geom_vline(xintercept = 2017, linetype = "dashed", colour = "firebrick") +
  labs(x = "Année", y = "Coefficient (réf. 2016)", title = "Event study H32", colour = NULL) +
  theme_minimal()

print(fig_event_h12)
print(fig_event_h32)
ggsave(file.path(out_did, "fig_event_h12.png"), fig_event_h12, width = 9, height = 6, dpi = 300)
ggsave(file.path(out_did, "fig_event_h32.png"), fig_event_h32, width = 9, height = 6, dpi = 300)

## Tests joints de Wald : plateau vs croissance continue ----
cat("\n=== Test joint H12 : 2017=2018=2019=2020 ===\n")
print(linearHypothesis(event_h12, c(
  "annee::2017:D = annee::2018:D", "annee::2018:D = annee::2019:D", "annee::2019:D = annee::2020:D"
)))
cat("\n=== Test joint H32 : 2017=2018=2019=2020 ===\n")
print(linearHypothesis(event_h32, c(
  "annee::2017:D = annee::2018:D", "annee::2018:D = annee::2019:D", "annee::2019:D = annee::2020:D"
)))
# Les deux tests rejettent l'hypothèse de plateau (H12 p=1,8e-06 ; H32
# p<2,2e-16) : dynamique qui continue d'évoluer après le choc, pas un
# ajustement ponctuel figé dès 2017.

# 5. TESTS DE ROBUSTESSE ----

## 5a. Placebo (2015, 2016) : twfe / twfe_ctrl ----
placebo_test <- function(annee_placebo, var_dep, data) {
  d <- copy(data)
  d[, post_placebo := as.integer(annee >= annee_placebo)]
  d[, Dit_placebo   := D * post_placebo]
  list(
    twfe      = feols(as.formula(paste(var_dep, "~ Dit_placebo | idcom + annee")), data = d, cluster = ~idcom),
    twfe_ctrl = feols(as.formula(paste(var_dep, "~ Dit_placebo + i(annees_depuis_mvt_reel, ref = -1) | idcom + annee")), data = d, cluster = ~idcom)
  )
}

placebo_h12_2015 <- placebo_test(2015, "th_com_vote", pf_brice)
placebo_h12_2016 <- placebo_test(2016, "th_com_vote", pf_brice)
placebo_h32_2015 <- placebo_test(2015, "th_epci_vote", pf_brice)
placebo_h32_2016 <- placebo_test(2016, "th_epci_vote", pf_brice)

cat("=== Placebo H12 : 2015 et 2016, twfe vs twfe_ctrl ===\n")
etable(placebo_h12_2015$twfe, placebo_h12_2015$twfe_ctrl,
       placebo_h12_2016$twfe, placebo_h12_2016$twfe_ctrl, keep_raw = "Dit_placebo")

cat("\n=== Placebo H32 : 2015 et 2016, twfe vs twfe_ctrl ===\n")
etable(placebo_h32_2015$twfe, placebo_h32_2015$twfe_ctrl,
       placebo_h32_2016$twfe, placebo_h32_2016$twfe_ctrl, keep_raw = "Dit_placebo")

## 5b. Sensibilité au seuil : twfe / twfe_ctrl ----
seuil_sensibilite <- function(seuil_max, data_typo = pf) {
  d <- data_typo[annee %in% 2014:2020]
  d[, D_seuil := fcase(pct_rs_12 < 1, 1L, pct_rs_12 > seuil_max, 0L, default = NA_integer_)]
  d <- d[!is.na(D_seuil)]
  d[, post := as.integer(annee >= 2017)]
  d[, Dit_seuil := D_seuil * post]
  
  twfe_h12      <- feols(th_com_vote  ~ Dit_seuil | idcom + annee, data = d, cluster = ~idcom)
  twfe_h12_ctrl <- feols(th_com_vote  ~ Dit_seuil + i(annees_depuis_mvt_reel, ref = -1) | idcom + annee, data = d, cluster = ~idcom)
  twfe_h32      <- feols(th_epci_vote ~ Dit_seuil | idcom + annee, data = d, cluster = ~idcom)
  twfe_h32_ctrl <- feols(th_epci_vote ~ Dit_seuil + i(annees_depuis_mvt_reel, ref = -1) | idcom + annee, data = d, cluster = ~idcom)
  
  data.table(
    seuil = seuil_max, n_control = d[D_seuil == 0 & annee == 2017, .N],
    coef_h12 = coef(twfe_h12)["Dit_seuil"], coef_h12_ctrl = coef(twfe_h12_ctrl)["Dit_seuil"],
    coef_h32 = coef(twfe_h32)["Dit_seuil"], coef_h32_ctrl = coef(twfe_h32_ctrl)["Dit_seuil"]
  )
}

sensibilite_seuils <- rbindlist(lapply(c(50, 40, 30, 20, 10, 5), seuil_sensibilite))
cat("\n=== Sensibilité au seuil de contrôle ===\n")
print(sensibilite_seuils)
# Coefficient décroît progressivement avec le seuil, sans inversion de signe
# ni saut brutal -> conclusion stable quel que soit le choix du seuil à 40%.

## Table façon Brice, format etable, par seuil
table_par_seuil <- function(seuil_max, data_typo = pf) {
  d <- data_typo[annee %in% 2014:2020]
  d[, D_seuil := fcase(pct_rs_12 < 1, 1L, pct_rs_12 > seuil_max, 0L, default = NA_integer_)]
  d <- d[!is.na(D_seuil)]
  d[, post := as.integer(annee >= 2017)]
  d[, Dit_seuil := D_seuil * post]
  
  twfe_h12_ctrl <- feols(th_com_vote  ~ Dit_seuil + i(annees_depuis_mvt_reel, ref = -1) | idcom + annee, data = d, cluster = ~idcom)
  twfe_h32_ctrl <- feols(th_epci_vote ~ Dit_seuil + i(annees_depuis_mvt_reel, ref = -1) | idcom + annee, data = d, cluster = ~idcom)
  twfe_e12_ctrl <- feols(tf_com_vote  ~ Dit_seuil + i(annees_depuis_mvt_reel, ref = -1) | idcom + annee, data = d, cluster = ~idcom)
  twfe_e32_ctrl <- feols(tf_epci_vote ~ Dit_seuil + i(annees_depuis_mvt_reel, ref = -1) | idcom + annee, data = d, cluster = ~idcom)
  
  etable(twfe_h12_ctrl, twfe_h32_ctrl, twfe_e12_ctrl, twfe_e32_ctrl,
         keep_raw = "Dit_seuil", headers = c("H12", "H32", "E12", "E32"),
         title = paste0("Robustness Checks (twfe_ctrl), threshold ", seuil_max, "% secondary residences"))
}

table_par_seuil(5)
table_par_seuil(10)
table_par_seuil(20)
table_par_seuil(30)
table_par_seuil(40)
table_par_seuil(50)

message("\n=== Pipeline complet terminé. ===")