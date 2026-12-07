# build_communes_redistrictees.R ----
# Produit la liste des communes redistrictées 2014-2025
# grâce aux mod pertinents 
# exclut Corse et DOM
# Inpt : data/raw/insee/v_mvt_commune_2025.csv
# Output : data/intermediate/communes_redistrictees.rds

library(data.table)
library(here)

out <- here("data", "intermediate")
dir.create(out, showWarnings = FALSE)

# Lecture ----
mvt <- fread(here("data", "raw", "insee", "v_mvt_commune_2025.csv"),
             encoding = "UTF-8")  
setnames(mvt, tolower(names(mvt))) #en minuscule 

# Parse date ----
mvt[, date_eff := as.Date(date_eff)]
mvt[, year := as.integer(format(date_eff, "%Y"))]

# Garde 2014-2025 ----
mvt <- mvt[year >= 2014]

# Garde les mod pertinents ----
# 20=création, 21=rétablissement, 
# 30= suppression
# 31=fusion simple, 
# 32=commune nouvelle : pareil que 31 juste possibilité de communes déléguées (mais perte d'autonomie fiscale)
# 33=fusion association : A (commune principale)+ B (commune associée)+ C (commune associée)
# 34=fusion asso en fusion simple / supprime simplement le statut de « commune associée » des anciennes communes
  # entraine des suppressions d'idcom des anciennes commmunes associées 
#41 : changement de département : changement d'idcom
mvt <- mvt[mod %in% c(20, 21, 30, 31, 32, 33, 34, 41)]

# Pour mod==20 (création) et mod==21 (rétablissement) : on utilise com_ap ----
mvt[mod %in% c(20, 21), `:=`(com_av = com_ap, libelle_av = libelle_ap)]
# création donc uniformise avec com_après mouvement 

# Droppe Corse et DOM ----
mvt[, dep := substr(com_av, 1, 2)]
mvt <- mvt[!dep %in% c("2A", "2B", "97")]

# Une obs par code INSEE ----
mvt <- unique(mvt, by = "com_av")

# Garde uniquement les colonnes utiles ----
mvt <- mvt[, .(code_insee = com_av, libelle = libelle_av, year, date_eff, mod)]
cat("Communes redistrictées 2014-2025 :", nrow(mvt), "\n") #2848 
ncol(mvt)
saveRDS(mvt, file.path(out, "communes_redistrictees"))
cat("Sauvegardé : communes_redistrictees\n")
