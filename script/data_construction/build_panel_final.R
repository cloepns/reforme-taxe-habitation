# build_panel_final.R ---- 
# Créer le panel final : rei + covariates
# Filtre les grandes villes (outliers) + communes mortes 
# Créer les variables d'intérêt plus proprement
# Input  : data/intermediate/panel_rei.parquet 419 835 x 1 549 
#          data/intermediate/cov_geo14.parquet 36 237 x 39 
# Output : data/out/panel_final.parquet  419 276  obs x 1 597  dont 36 146 com
#                                         coms uniques :36 146 
#                                         redis=0 : 33 474                                        
#                                         redis=1 : 2 672

# 1. Setup ----
library(here)
library(arrow)
library(data.table)

int <- here("data", "intermediate")
out <- here("data", "final")
dir.create(out, recursive = TRUE, showWarnings = FALSE)

panel_rei <- as.data.table(read_parquet(file.path(int, "panel_rei")))
cov_geo14 <- as.data.table(read_parquet(file.path(int, "cov_geo14")))

message("Communes uniques panel_rei : ", uniqueN(panel_rei$idcom)) #36193
message("Communes uniques cov_geo14 : ", uniqueN(cov_geo14$idcom)) #36237

diff_rei_only <- setdiff(panel_rei$idcom, cov_geo14$idcom)
print(diff_rei_only)
diff_cov_only <- setdiff(cov_geo14$idcom, panel_rei$idcom)
print(diff_cov_only)
unique(panel_rei[idcom %in% diff_rei_only, .(idcom, redistrictee)])
unique(cov_geo14[idcom %in% diff_cov_only, .(idcom, redistrictee)])

# 2. Filtres pour traiter ces différences ----
## arrondissements PLM sur cov_geo14  ----
is_plm_arrdt <- function(idcom) {
  idcom %in% c(paste0("751", sprintf("%02d", 1:20)),
               paste0("6938", 1:9),
               paste0("1320", 1:9), paste0("132", 10:16))
}
cov_geo14 <- cov_geo14[!is_plm_arrdt(idcom)]

## filtre communes ----
retab <- c("55138", "76601")
Suzan <- "09304"
cov_geo14 <- cov_geo14[!idcom %in% Suzan]
panel_rei <- panel_rei[!idcom %in% retab]

message("Communes uniques panel_rei : ", uniqueN(panel_rei$idcom)) #36191
message("Communes uniques cov_geo14 : ", uniqueN(cov_geo14$idcom)) #36191

# 3. Jonction panel × covariates (inner join) ----
cov_geo14[, redistrictee := NULL]
panel_final <- merge(panel_rei, cov_geo14, by = "idcom")

obs_par_commune <- panel_final[panel_final$redistrictee == 0, .N, by = idcom]
cat("Communes avec exactement 12 obs :", sum(obs_par_commune$N == 12), "\n")
cat("Communes avec moins de 12 obs   :", sum(obs_par_commune$N < 12), "\n")
cat("Communes avec plus de 12 obs    :", sum(obs_par_commune$N > 12), "\n")
cat("Doublons idcom x annee :", sum(duplicated(panel_final[, .(idcom, annee)])), "\n")
cat("idcom ≠ 5 caractères   :", sum(nchar(panel_final$idcom) != 5), "\n")

# 4. Filtres additionnels ----
## Suppression des grandes villes (outliers, seuil ~99.9e percentile) ----
seuil_grandes_villes <- 100000
grandes_villes_ids <- panel_final[pop_tot_12 >= seuil_grandes_villes, unique(idcom)]
cat("Communes exclues (grandes villes, pop >=", seuil_grandes_villes, ") :",
    length(grandes_villes_ids), "\n")
panel_final <- panel_final[pop_tot_12 < seuil_grandes_villes]

## filtre "communes mortes pour la France", Bataille de Verdun : 0 habitant ----
communes_mortes_meuse <- c("55039", "55050", "55139", "55189", "55239", "55307")
panel_final <- panel_final[!idcom %in% communes_mortes_meuse]

# 5. Création des variables d'intérêt ----
## taux de taxe d'habitation ----

panel_final[, th_com_vote  := fcoalesce(as.numeric(h12vote), as.numeric(h12))]
panel_final[, th_epci_vote := fcoalesce(as.numeric(h32vote), as.numeric(h32))]
panel_final[, bloc_vote    := th_com_vote + th_epci_vote]

panel_final[, tf_com_vote   := fcoalesce(as.numeric(e12vote), as.numeric(e12))]
panel_final[, tf_epci_vote := fcoalesce(as.numeric(e32vote), as.numeric(e32))]
panel_final[, bloc_vote_tf_brut := tf_com_vote + tf_epci_vote]

panel_final[, e42_2020 := as.numeric(e42[annee == 2020][1]), by = idcom]
panel_final[, tf_com_vote_net := fifelse(annee >= 2021,
                                         tf_com_vote - e42_2020,
                                         tf_com_vote)]
panel_final[, bloc_vote_tf := tf_com_vote_net + tf_epci_vote]

# 6. Sauvegarde ----
uniqueN(panel_final$idcom) #36 146
message("Dimensions : ", nrow(panel_final), " obs x ", ncol(panel_final), " variables")

uniqueN(panel_final[redistrictee == 0, idcom]) #33 474
uniqueN(panel_final[redistrictee == 1, idcom]) #2 672
uniqueN(panel_final[is.na(redistrictee), idcom]) #0

write_parquet(panel_final, file.path(out, "panel_final"))
message("Sauvegardé : panel_final")