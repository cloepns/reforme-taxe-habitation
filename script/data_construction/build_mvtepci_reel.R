# build_mvtepci_reel.R ----
# diagnostic vu sur les stats des: 
# en 2017, le taux TH interco augmente pour toutes les communes 
# coincide avec un mouvement au niveau des interco - une covariate identifiable "facilement" grâce à la base de C.Tricaud
# si les groupes C & T ne sont pas balancés sur cette covariate = effet pas annulé -> biais dans l'estimation
# 
# étape 1 : construire proprement cette covariate - identifié clairement les cas où le taux bouge le plus 
# étape 2 : tableau de balance 
#
# Construit mvtepci_reel (fusion_pure + transfert_direct) et
# annees_depuis_mvt_reel, validés par les diagnostics ci-dessous, puis les
# intègre directement dans panel_analyse.
#
# Input  : data/final/panel_analyse.parquet
#          data/raw/insee/EIMC_CHANGE_2000_2024.csv
# Output : data/final/panel_analyse.parquet (enrichi, écrasé)

library(here)
library(data.table)
library(arrow)
library(openxlsx)

final <- here("data", "final")
out <- here("output", "diag_mvt_epci")
dir.create(out, recursive = TRUE, showWarnings = FALSE)

pf <- as.data.table(read_parquet(file.path(final, "panel_analyse")))

# 1. Construction de la typologie du mvt ----
eimc_change <- fread(here("data", "raw", "insee", "EIMC_CHANGE_2000_2024.csv"), encoding = "UTF-8")
setnames(eimc_change, "insee", "idcom")

# pf est au fomrat long : une commune et une année par ligne # format eimc_change 
# code en dessous transfo eimc_change en format long

transitions <- paste0(2013:2021, "_", 2014:2022)

type_mvt_list <- lapply(transitions, function(t) { #appliquer function à t ds transitions
  y1 <- as.integer(sub("_.*", "", t)) # _.* match 2017; "" remplace par du vide => 2016
  y2 <- as.integer(sub(".*_", "", t))
  # créer les 2 entiers prêt pour le nom des colonnes suivantes 
  
  col_same     <- paste0("same_lists_", t)
  col_pure     <- paste0("pure_merger_", t)
  col_siren_y1 <- paste0("siren_eimc_", y1)
  col_siren_y2 <- paste0("siren_eimc_", y2)
  col_nbmun_y1 <- paste0("nbmun_eimc_banatic_", y1)
  col_nbmun_y2 <- paste0("nbmun_eimc_banatic_", y2)
  
  if (!all(c(col_same, col_pure, col_siren_y1, col_siren_y2,
             col_nbmun_y1, col_nbmun_y2) %in% names(eimc_change))) {
    return(NULL)  # transition non couverte par la source -> ignorée proprement
  }
  
  siren_y1 <- eimc_change[[col_siren_y1]]
  #vecteur qui contient le SIREN de l'EPCI de rattachement de chaque commune en y1
  siren_y2 <- eimc_change[[col_siren_y2]]
  
  # construit une nouvelle table à partir de 0
  dt <- data.table(
    idcom       = eimc_change$idcom,
    annee       = y2, #convention: étiquette en y2 si transition 
    siren_y1    = siren_y1,
    siren_y2    = siren_y2,
    same_lists  = as.integer(eimc_change[[col_same]]), 
    #va dans tableau eimc_change, et trouve  colonne dont le nom est écrit dans boite col_same
    # prend valeur 
    pure_merger = as.integer(eimc_change[[col_pure]]),
    isole_y1    = siren_y1 == "NoEIMC",
    isole_y2    = siren_y2 == "NoEIMC",
    nbmun_y1    = as.integer(eimc_change[[col_nbmun_y1]]),
    nbmun_y2    = as.integer(eimc_change[[col_nbmun_y2]])
  )
  
  # La commune bouge si son propre SIREN EPCI change (isolement inclus)
  dt[, commune_bouge := siren_y1 != siren_y2]
  
  dt[, type_mvt := fcase(
    # --- La commune bouge elle-même ---
    commune_bouge & isole_y1 & !isole_y2,                    "isolee_rejoint_epci",
    commune_bouge & !isole_y1 & isole_y2,                    "devient_isolee",
    commune_bouge & !isole_y1 & !isole_y2 & pure_merger==1,  "fusion_pure",
    commune_bouge & !isole_y1 & !isole_y2 & pure_merger!=1,  "transfert_direct",
    # --- La commune reste, mais son EPCI change de composition ---
    !commune_bouge & same_lists == 0 & nbmun_y2 > nbmun_y1,  "epci_grossit",
    !commune_bouge & same_lists == 0 & nbmun_y2 < nbmun_y1,  "epci_retrecit",
    !commune_bouge & same_lists == 0,                        "epci_change_compo_indetermine",
    # --- Rien ne se passe ---
    default = "stable"
  )]
  
  dt[, .(idcom, annee, type_mvt)]
})

typologie_mvt <- rbindlist(type_mvt_list, fill = TRUE)
# création in fine de la table en long avec colonnes de eim_change + type_mvt 
pf[, type_mvt := NULL]   
pf_typo <- merge(pf, typologie_mvt, by = c("idcom", "annee"), all.x = TRUE)
pf_typo <- pf_typo[annee %in% 2014:2022]
# 5 communes de haute_marne qui n'apparaissent pas dans eimc_change 
pf_typo[idcom == "52033"]


# 2. Analyse 1 : Répartition mvt par an ----
##2.1 : Pct mvt par an - Ampleur du sujet: cb de com ont subi mvt epci en 2017? ----

total_mvt_an <- pf_typo[type_mvt != "stable", .(total_annee = .N), by = annee]
total_com_uniques_an <- pf_typo[, .(n_communes = uniqueN(idcom)), by = annee]
total_mvt_an <- pf_typo[type_mvt != "stable", .(total_annee = .N), by = annee]
pct_mvt_an <- merge(total_mvt_an, total_com_uniques_an, by = "annee", all.y = TRUE)
pct_mvt_an[is.na(total_annee), total_annee := 0]
pct_mvt_an[, pct_mvt := round(100 * total_annee / n_communes, 1)]
cat("\n=== Taux global de mouvement EPCI par année ===\n")
print(pct_mvt_an[order(annee)])
# 2017 : 58 % des communes ont connu un mvt niveau interco 
# 2014 : 28 %
# mais les mvts se distinguent par nature et donc pas propension à modif TH niveau com : 
#                   - com peut-être spectatrices : son epci connait un changement mais pas elle
#                   - com actrices : coms qui connaissent le mvt elles-même


##2.1 : Type de mvt dominant ----
repartition <- pf_typo[type_mvt != "stable", .N, by = .(annee, type_mvt)]
totaux      <- pf_typo[type_mvt != "stable", .(total_annee = .N), by = annee]
repartition_type_mvt <- merge(repartition, totaux, by = "annee")
repartition_type_mvt[, pct := round(100 * N / total_annee, 1)]
cat("=== Répartition des types de mouvement par année ===\n")
print(repartition_type_mvt[order(annee, -pct)])
# 2014 et 2017 : pics de mouvements ET dominés par fusion_pure/transfert_direct
# 2015-16 et 2018-24 : dominés par epci_grossit/retrecit
# (communes spectatrices). Cohérent avec le calendrier légal du
# SDCI (loi NOTRe, 7 août 2015), dont les arrêtés préfectoraux définitifs
# entrent en vigueur au 1er janvier 2017 -- antérieur et indépendant de
# l'annonce de la réforme TH (février 2017).


# 3. Construction de mvtepci_reel et annees_depuis_mvt_reel ----

pf_typo[, mvtepci_reel := as.integer(type_mvt %in% c("fusion_pure", "transfert_direct"))]

setorder(pf_typo, idcom, annee) #nécessaire car code d'après raisonne en ligne "d'après-avant"

pf_typo[, derniere_annee_mvt_reel := fifelse(mvtepci_reel == 1, annee, NA_integer_)]
# année exacte : seule les années de mvtepci_reel contienne annee ds derniere_annee_mvt_reel
pf_typo[, derniere_annee_mvt_reel := nafill(derniere_annee_mvt_reel, type = "locf"), by = idcom]
# mémoire : locf : last observation carried forward : dernière obs connue vers l'avant  
pf_typo[, annees_depuis_mvt_reel  := fifelse(is.na(derniere_annee_mvt_reel), -1L, annee - derniere_annee_mvt_reel)]
# -1 jamais de mvt car 0 c'est l'année du mvt 

pf_typo[, th_com_lag  := shift(th_com_vote),  by = idcom]
# crée colonne th_com_lag avec valeurs de th_com_cote mais a décalé d'une ligne pour faire la diff 
pf_typo[, th_epci_lag := shift(th_epci_vote), by = idcom]
pf_typo[, delta_th_com  := th_com_vote  - th_com_lag] #unité : points de pourcentage 
pf_typo[, delta_th_epci := th_epci_vote - th_epci_lag]

# 4. Analyse 2 : balance mvtepci_reel entre groupes ----
# Condition nécessaire pour que le contrôle soit pertinent dans le DiD (sinon
# choc commun aux deux groupes, neutralisé par la double différence).
# les cov sont bien en millésime 2014!!!
pf_typo[, groupe_brice := fcase(
  pct_rs_12 <  1,  "Treated (RS<1%)",
  pct_rs_12 >  40, "Control (RS>40%)",
  default = NA_character_
)]

pf_brice <- pf_typo[annee %in% 2014:2020 & !is.na(groupe_brice)]
pf_brice[, treated := as.integer(groupe_brice == "Treated (RS<1%)")]
pf_brice[, post    := as.integer(annee >= 2017)]

cat("=== Effectifs des groupes (2017), comparaison avec Brice (Treated=3521, Control=2260) ===\n")
print(pf_typo[annee == 2017 & !is.na(groupe_brice), .N, by = groupe_brice])

balance_mvtreel <- pf_typo[annee == 2017 & !is.na(groupe_brice), .(
  pct_mvtepci_reel = round(mean(mvtepci_reel == 1, na.rm = TRUE) * 100, 1),
  n = .N
), by = groupe_brice]
cat("\n=== Balance mvtepci_reel entre groupes (2017) ===\n")
print(balance_mvtreel)

# Control : 54.0% exposé (n=2253) vs Treated : 38.3% (n=3610)
# le contrôle mvtepci_reel n'est pas neutralisé par la double
# différence, nécessaire dans le DiD


# 5. Analyse 3 : Var TH par type de mvt ----
## 5.1 variation TH par type de mouvement

# en moyenne de 2014-2024
var_th_type_mvt <- pf_typo[type_mvt != "stable", .(
  n = .N,
  moy_delta_com  = round(mean(delta_th_com,  na.rm = TRUE), 3),
  moy_delta_epci = round(mean(delta_th_epci, na.rm = TRUE), 3),
  med_delta_com  = round(median(delta_th_com,  na.rm = TRUE), 3),
  med_delta_epci = round(median(delta_th_epci, na.rm = TRUE), 3)
), by = type_mvt][order(-n)]
cat("\n=== Hétérogénéité : delta taux TH par type de mouvement ===\n")
print(var_th_type_mvt)
# fusion_pure/transfert_direct : effet miroir net (com -0.92/-1.23,
# epci +1.00/+0.85, signes opposés, magnitudes proches).
# epci_grossit/retrecit : quasi nul des deux côtés (~+0.05 à +0.13).
# isolee_rejoint_epci  : miroir le plus fort (-1.40/+1.81) mais n=481 seulement,
# non retenu dans mvtepci_reel faute d'effectif suffisant.
# -> mvtepci_reel = fusion_pure + transfert_direct, confirmé.

# par année pour id le choc 2017
ordre_type_mvt <- c("epci_change_compo_indetermine", "epci_grossit", "epci_retrecit",
                    "devient_isolee", "isolee_rejoint_epci",
                    "fusion_pure", "transfert_direct", "stable")

var_th_type_mvt_annee <- pf_typo[, .(
  n = .N,
  moy_delta_com  = round(mean(delta_th_com,  na.rm = TRUE), 3),
  moy_delta_epci = round(mean(delta_th_epci, na.rm = TRUE), 3),
  med_delta_com  = round(median(delta_th_com,  na.rm = TRUE), 3),
  med_delta_epci = round(median(delta_th_epci, na.rm = TRUE), 3)
), by = .(type_mvt, annee)]

var_th_type_mvt_annee[, type_mvt := factor(type_mvt, levels = ordre_type_mvt)]
setorder(var_th_type_mvt_annee, type_mvt, annee)

cat("\n=== Hétérogénéité : delta taux TH par type de mouvement et par année ===\n")
print(var_th_type_mvt_annee, nrows = Inf)

# mvt considérés comme actifs : effet miroir peu importe l'année
# reste : 0
# anomalie : 2016 transfert_direct pk effet mirroir inversé?

transfert_2016 <- pf_typo[type_mvt == "transfert_direct" & annee == 2016 &
                            !is.na(delta_th_com) & !is.na(delta_th_epci)]
summary(transfert_2016$delta_th_com)
summary(transfert_2016$delta_th_epci)
quantile(transfert_2016$delta_th_com, probs = c(0.01, 0.05, 0.25, 0.5, 0.75, 0.95, 0.99), na.rm = TRUE)

transfert_2016 <- pf_typo[type_mvt == "transfert_direct" & annee == 2016 &
                            !is.na(delta_th_com) & !is.na(delta_th_epci)]
transfert_2016[, dep := substr(idcom, 1, 2)]
transfert_2016[, .N, by = dep][order(-N)][1:15]

inverse_2016 <- transfert_2016[delta_th_com > 0.5 & delta_th_epci < -0.5]
cat("Communes avec effet inversé marqué:", nrow(inverse_2016), "sur", nrow(transfert_2016), "\n")
inverse_2016[, .N, by = dep][order(-N)][1:15]
# sur les 86 communes à effet inversé, 77 sur 86 (soit 90%) viennent des départements 91, 92, 93, 94, 95
# 2016: création de la Métropole du Grand Paris (1er janvier 2016), 
# qui a réorganisé en profondeur l'intercommunalité de la petite couronne — 
# dissolution de nombreux EPCI préexistants et transferts de communes vers de nouveaux établissements publics territoriaux (EPT). 
# Ce n'est pas un "transfert direct" classique .

## 5.2 pct com qui ajustent par type de mvt
SEUIL_BRUIT <- 0.001
taux_ajustement <- pf_typo[, .(
  n              = .N,
  pct_ajuste_com = round(100 * mean(abs(delta_th_com)  >= SEUIL_BRUIT, na.rm = TRUE), 1),
  pct_ajuste_epci= round(100 * mean(abs(delta_th_epci) >= SEUIL_BRUIT, na.rm = TRUE), 1)
), by = type_mvt][order(-pct_ajuste_epci)]

cat("=== Part des communes qui ajustent RÉELLEMENT leur taux (seuil 0.001), par type ===\n")
print(taux_ajustement)
# transfert_direct : 50% ajustent com et 93% epci 
# pourquoi 50% des coms n'ajustent pas leur taux TH => cofounder?

# 6. Analyse 4 : mvt_epci_r & le reste = pareil sur les cov? ----
profil_ajustement <- pf_typo[
  annee == 2017, .(
    n                  = .N,
    pop_moy            = round(mean(pop_tot_12, na.rm = TRUE), 0),
    pop_med            = round(median(pop_tot_12, na.rm = TRUE), 0),
    revenu_med_moy     = round(mean(med_nv_13, na.rm = TRUE), 0),
    pct_rs_moy         = round(mean(pct_rs_12, na.rm = TRUE), 1),
    ecart_initial_moy  = round(mean(abs(th_com_lag - th_epci_lag), na.rm = TRUE), 2),
    ecart_initial_med  = round(median(abs(th_com_lag - th_epci_lag), na.rm = TRUE), 2)
  ), by = .(mvtepci_reel, ajuste = delta_th_com != 0)
][order(-mvtepci_reel, -ajuste)]

cat("=== Profil comparé : mvtepci_reel vs reste du panel, croisé avec ajustement (hors 2014) ===\n")
print(profil_ajustement)

## . Tests d'importance des variables ? ML ? Regressions ? 
# à faire si le temps 

# Sauvgarde des résultats en excel ----
wb <- createWorkbook()

# Analyse 1
addWorksheet(wb, "taux_mvt_global")
writeData(wb, "taux_mvt_global", pct_mvt_an)

addWorksheet(wb, "repartition_type_mvt")
writeData(wb, "repartition_type_mvt", repartition_type_mvt)

# Analyse 2
addWorksheet(wb, "balance_mvtreel")
writeData(wb, "balance_mvtreel", balance_mvtreel)

# Analyse 3 
addWorksheet(wb, "var_th_type_mvt")
writeData(wb, "var_th_type_mvt", var_th_type_mvt)

addWorksheet(wb, "taux_ajustement")
writeData(wb, "taux_ajustement", taux_ajustement)

# Analyse 4
addWorksheet(wb, "profil_ajustement")
writeData(wb, "profil_ajustement", profil_ajustement)

saveWorkbook(wb, file.path(out, "analyses_mvtepci.xlsx"), overwrite = TRUE)
message("Classeur Excel enregistré : ", file.path(out, "analyses_mvtepci.xlsx"))

# Sauvgarde ddes nvelles colonnes ----
pf_typo[, `:=`(
  derniere_annee_mvt_reel = NULL,
  th_com_lag              = NULL,
  th_epci_lag              = NULL,
  delta_th_com             = NULL,
  delta_th_epci            = NULL,
  groupe_brice             = NULL,
  taille                   = NULL
)]

uniqueN(pf_typo$idcom) # 33 474 
write_parquet(pf_typo, file.path(final, "panel_analyse"))
