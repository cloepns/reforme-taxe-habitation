# build_mvtepci_reel.R ----
# Analyse d'aborde de la typologie fine des mouvements de perimetre EPCI, distinguant :
#   Axe 1 : la commune elle-meme change de SIREN EPCI (elle "bouge")
#   Axe 2 : la commune garde son SIREN, mais son EPCI change de composition
#           autour d'elle (elle est "spectatrice" d'un changement)
# Objectif : identifier les mvtepci qui impact réellement la tf + construction de la variable 
#
# Input  : data/raw/insee/EIMC_CHANGE_2000_2024.csv, panel pf (redistrictee==0)
# Output : panel_analyse (panel_analyse + ..), stats par type

# Set-up ----
# 0. Fonction utilitaire : nbmun reconstruit a la volee
# Pas de colonne nbmun_{annee} dans la source -> on la derive nous-memes en
# comptant, pour l'annee donnee, combien de communes partagent chaque SIREN
# EPCI (NoEIMC exclu, ce n'est pas un EPCI).

compute_nbmun <- function(col_siren) {
  tab <- table(col_siren[col_siren != "NoEIMC"])
  setNames(as.integer(tab), names(tab))
}

# Reste
library(data.table)



mvt_raw <- fread(here("data", "raw", "insee", "EIMC_CHANGE_2000_2024.csv"), encoding = "UTF-8")
setnames(mvt_raw, "insee", "idcom")

# Mouvements par an ----
  print(
    obs_mvtepci <- pf[, .(
      n_mvt = sum(mvtepci == 1, na.rm = TRUE),
      n_total = .N,
      pct_mvt = round(100 * sum(mvtepci == 1, na.rm = TRUE) / .N, 1)
    ), by = annee][order(annee)]
  )

# 2014: 27.9
# 2015: 2.9
# 2016: 6.7
# 2017: 58.0
# 2018: 11.9
# 2019: 5.4
# 2020: 3.2
# 2021: 0.5
# 2022: 1.7
# 2023: 1.5
# 2024: 0.9
# 2025: 0.0

# 2014+2018,2018 = années de mvt epci 

# 1. Construction de la typologie, transition par transition ----

transitions <- paste0(2013:2023, "_", 2014:2024)

type_mvt_list <- lapply(transitions, function(t) {
  y1 <- as.integer(sub("_.*", "", t))
  y2 <- as.integer(sub(".*_", "", t))
  
  col_same     <- paste0("same_lists_", t)
  col_pure     <- paste0("pure_merger_", t)
  col_siren_y1 <- paste0("siren_eimc_", y1)
  col_siren_y2 <- paste0("siren_eimc_", y2)
  
  if (!all(c(col_same, col_pure, col_siren_y1, col_siren_y2) %in% names(mvt_raw))) {
    return(NULL)  # transition non couverte par la source -> ignoree proprement
  }
  
  siren_y1 <- mvt_raw[[col_siren_y1]]
  siren_y2 <- mvt_raw[[col_siren_y2]]
  
  nbmun_map_y1 <- compute_nbmun(siren_y1)
  nbmun_map_y2 <- compute_nbmun(siren_y2)
  
  dt <- data.table(
    idcom       = mvt_raw$idcom,
    annee       = y2,
    siren_y1    = siren_y1,
    siren_y2    = siren_y2,
    same_lists  = as.integer(mvt_raw[[col_same]]),
    pure_merger = as.integer(mvt_raw[[col_pure]]),
    isole_y1    = siren_y1 == "NoEIMC",
    isole_y2    = siren_y2 == "NoEIMC",
    nbmun_y1    = unname(nbmun_map_y1[siren_y1]),
    nbmun_y2    = unname(nbmun_map_y2[siren_y2])
  )
  
  # La commune bouge si son propre SIREN EPCI change (isolement inclus)
  dt[, commune_bouge := siren_y1 != siren_y2]
  
  dt[, type_mvt := fcase(
    # --- La commune bouge elle-meme ---
    commune_bouge & isole_y1 & !isole_y2,                 "entree_isolement",
    commune_bouge & !isole_y1 & isole_y2,                  "sortie_isolement",
    commune_bouge & !isole_y1 & !isole_y2 & pure_merger==1, "fusion_pure",
    commune_bouge & !isole_y1 & !isole_y2 & pure_merger!=1, "transfert_direct",
    # --- La commune reste, mais son EPCI change de composition ---
    !commune_bouge & same_lists == 0 & nbmun_y2 > nbmun_y1, "epci_grossit",
    !commune_bouge & same_lists == 0 & nbmun_y2 < nbmun_y1, "epci_retrecit",
    !commune_bouge & same_lists == 0,                       "epci_change_compo_indetermine",
    # --- Rien ne se passe ---
    default = "stable"
  )]
  
  dt[, .(idcom, annee, type_mvt)]
})

typologie_mvt <- rbindlist(type_mvt_list, fill = TRUE)

# 2. Merge sur le panel filtre (redistrictee == 0) ----

pf_typo <- merge(
  pf,
  typologie_mvt,
  by = c("idcom", "annee"),
  all.x = TRUE
)
pf_typo[is.na(type_mvt), type_mvt := "stable"]  # transitions hors couverture EIMC (2025, communes non matchees)

# 3. Répartition des types par année ----

repartition <- pf_typo[type_mvt != "stable", .N, by = .(annee, type_mvt)]
totaux      <- pf_typo[type_mvt != "stable", .(total_annee = .N), by = annee]
repartition <- merge(repartition, totaux, by = "annee")
repartition[, pct := round(100 * N / total_annee, 1)]
cat("=== Repartition des types de mouvement par annee ===\n")
print(repartition[order(annee, -pct)])

# Répartition des mouvements par année ----
# 2014 et 2017 : pics de mouvements ET dominés par fusion_pure/transfert_direct
# (communes actrices). 2015-16 et 2018-24 : dominés par epci_grossit/retrecit
# (communes spectatrices). -> 2017 concentre le mécanisme institutionnel
# pertinent pour mvtepci_reel, pas juste un pic de volume.


# 4. Est-ce que les taux montent/descendent différemment selon le type ? ----
# Comparaison du delta th_com_vote / th_epci_vote l'annee du mouvement,
# par type -- teste directement l'heterogeneite demandee.

setorder(pf_typo, idcom, annee)
pf_typo[, th_com_lag  := shift(th_com_vote),  by = idcom]
pf_typo[, th_epci_lag := shift(th_epci_vote), by = idcom]
pf_typo[, delta_th_com  := th_com_vote  - th_com_lag]
pf_typo[, delta_th_epci := th_epci_vote - th_epci_lag]

heterogeneite <- pf_typo[type_mvt != "stable", .(
  n = .N,
  moy_delta_com  = round(mean(delta_th_com,  na.rm = TRUE), 3),
  moy_delta_epci = round(mean(delta_th_epci, na.rm = TRUE), 3),
  med_delta_com  = round(median(delta_th_com,  na.rm = TRUE), 3),
  med_delta_epci = round(median(delta_th_epci, na.rm = TRUE), 3)
), by = type_mvt][order(-n)]

cat("\n=== Heterogeneite : delta taux TH par type de mouvement ===\n")
print(heterogeneite)
# Hétérogénéité delta TH par type de mouvement ----
# fusion_pure/transfert_direct : effet miroir net (com -0.92/-1.23,
# epci +1.00/+0.85, signes opposés, magnitudes proches).
# epci_grossit/retrecit : quasi nul des deux côtés (~+0.05 à +0.13).
# entree_isolement : miroir le plus fort (-1.40/+1.81) mais n=481 seulement,
# à confirmer avant inclusion dans mvtepci_reel.
# Médiane à 0 partout : effet porté par un sous-groupe, pas uniforme.
# -> mvtepci_reel = fusion_pure + transfert_direct, confirmé.

# médiane à 0 - cb de communes par groupe bougent réellement? 
# La médiane à 0 est-elle juste la rigidité générale des taux, ou un vrai
# signe que la catégorie ne fait rien ? -> comparer le TAUX de communes qui
# ajustent réellement (delta != 0), par type de mouvement

taux_ajustement <- pf_typo[, .(
  n              = .N,
  pct_ajuste_com = round(100 * mean(delta_th_com != 0, na.rm = TRUE), 1),
  pct_ajuste_epci= round(100 * mean(delta_th_epci != 0, na.rm = TRUE), 1)
), by = type_mvt][order(-pct_ajuste_epci)]

cat("=== Part des communes qui ajustent réellement leur taux, par type ===\n")
print(taux_ajustement)

# EPCI : transfert_direct/fusion_pure ~93% vs stable 28% (quasi mécanique,
# nouveau SIREN = nouveau taux affiché).
# Commune : transfert_direct/fusion_pure 43-50% vs stable 13.6% -- 3-4x plus
# élevé, signal comportemental réel (rien n'oblige la commune à ajuster).
# entree_isolement : profil à part (fort côté commune 35%, faible côté EPCI
# 20%, cohérent avec un rattachement à un taux déjà proche).
# -> Confirme que la catégorisation capte un vrai effet concentré, pas un
# artefact : la médiane à 0 reflète juste la rigidité générale des taux.

# il y a bien un mouvement intéressant, 
# reste à savoir si controle/treated ne neutralisent pas cet effet 

# Test de déséquilibre ---- : mvtepci_reel (fusion_pure + transfert_direct) entre
# groupes traité/contrôle de Brice, 2017 -- condition nécessaire pour que le
# contrôle mvtepci_reel soit pertinent dans le DiD (sinon choc commun, neutralisé
# par la double différence)

balance_reel <- pf_typo[annee == 2017 & !is.na(groupe_brice), .(
  pct_mvtepci_reel = round(mean(mvtepci_reel == 1, na.rm = TRUE) * 100, 1),
  n = .N
), by = groupe_brice]

cat("=== Balance mvtepci_reel entre groupes (2017) ===\n")
print(balance_reel)

# Control : 54.0% exposé (n=2253) vs Treated : 38.3% (n=3610)
# les communes avec plus de RS connaissent ausssi plus de mvt_reel epci


## 0a. Construction de la typologie mvtepci_reel ----
# (cf. hetero_mvtepci.R pour la construction détaillée et sa validation :
# effet miroir concentré sur fusion_pure/transfert_direct, quasi nul sur
# epci_grossit/epci_retrecit -- cf. commentaires de validation ci-dessous)

mvt_raw <- fread(here("data", "raw", "insee", "EIMC_CHANGE_2000_2024.csv"), encoding = "UTF-8")
setnames(mvt_raw, "insee", "idcom")

compute_nbmun <- function(col_siren) {
  tab <- table(col_siren[col_siren != "NoEIMC"])
  setNames(as.integer(tab), names(tab))
}

transitions <- paste0(2013:2023, "_", 2014:2024)

type_mvt_list <- lapply(transitions, function(t) {
  y1 <- as.integer(sub("_.*", "", t))
  y2 <- as.integer(sub(".*_", "", t))
  
  col_same     <- paste0("same_lists_", t)
  col_pure     <- paste0("pure_merger_", t)
  col_siren_y1 <- paste0("siren_eimc_", y1)
  col_siren_y2 <- paste0("siren_eimc_", y2)
  
  if (!all(c(col_same, col_pure, col_siren_y1, col_siren_y2) %in% names(mvt_raw))) {
    return(NULL)
  }
  
  siren_y1 <- mvt_raw[[col_siren_y1]]
  siren_y2 <- mvt_raw[[col_siren_y2]]
  nbmun_map_y1 <- compute_nbmun(siren_y1)
  nbmun_map_y2 <- compute_nbmun(siren_y2)
  
  dt <- data.table(
    idcom       = mvt_raw$idcom,
    annee       = y2,
    siren_y1    = siren_y1,
    siren_y2    = siren_y2,
    same_lists  = as.integer(mvt_raw[[col_same]]),
    pure_merger = as.integer(mvt_raw[[col_pure]]),
    isole_y1    = siren_y1 == "NoEIMC",
    isole_y2    = siren_y2 == "NoEIMC",
    nbmun_y1    = unname(nbmun_map_y1[siren_y1]),
    nbmun_y2    = unname(nbmun_map_y2[siren_y2])
  )
  dt[, commune_bouge := siren_y1 != siren_y2]
  dt[, type_mvt := fcase(
    commune_bouge & isole_y1 & !isole_y2,                   "entree_isolement",
    commune_bouge & !isole_y1 & isole_y2,                   "sortie_isolement",
    commune_bouge & !isole_y1 & !isole_y2 & pure_merger==1, "fusion_pure",
    commune_bouge & !isole_y1 & !isole_y2 & pure_merger!=1, "transfert_direct",
    !commune_bouge & same_lists == 0 & nbmun_y2 > nbmun_y1, "epci_grossit",
    !commune_bouge & same_lists == 0 & nbmun_y2 < nbmun_y1, "epci_retrecit",
    !commune_bouge & same_lists == 0,                       "epci_change_compo_indetermine",
    default = "stable"
  )]
  dt[, .(idcom, annee, type_mvt)]
})

typologie_mvt <- rbindlist(type_mvt_list, fill = TRUE)

pf_typo <- merge(pf, typologie_mvt, by = c("idcom", "annee"), all.x = TRUE)
# NOTE : contrairement à mvtepci (brut), le recodage ci-dessous et le %in%
# utilisé pour mvtepci_reel ne peuvent jamais produire de NA -- toute donnée
# manquante (5 communes Haute-Marne hors EIMC, année 2025) est silencieusement
# comptée "stable"/0 plutôt que "inconnu". Volume négligeable (5/36 146
# communes), mais à garder en tête si mvtepci_reel est réutilisé au-delà de
# la période 2014-2020 couverte ici.
pf_typo[is.na(type_mvt), type_mvt := "stable"]

pf_typo[, mvtepci_reel := as.integer(type_mvt %in% c("fusion_pure", "transfert_direct"))]

setorder(pf_typo, idcom, annee)
pf_typo[, derniere_annee_mvt_reel := fifelse(mvtepci_reel == 1, annee, NA_integer_)]
pf_typo[, derniere_annee_mvt_reel := nafill(derniere_annee_mvt_reel, type = "locf"), by = idcom]
pf_typo[, annees_depuis_mvt_reel  := fifelse(is.na(derniere_annee_mvt_reel), -1L, annee - derniere_annee_mvt_reel)]

pf_typo[, th_com_lag  := shift(th_com_vote),  by = idcom]
pf_typo[, th_epci_lag := shift(th_epci_vote), by = idcom]
pf_typo[, delta_th_com  := th_com_vote  - th_com_lag]
pf_typo[, delta_th_epci := th_epci_vote - th_epci_lag]

message("Setup terminé : pf_typo construit, mvtepci_reel et annees_depuis_mvt_reel disponibles.")
