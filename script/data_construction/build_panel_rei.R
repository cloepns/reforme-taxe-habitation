# build_panel_rei.R
#
# 1. Empiler les données 
# 2. Clean panel_rei_brut 
#
# Input  : data/raw/parquet/REI_yr.parquet
#          data/intermediate/communes_redistrictees.rds
# Output : data/intermediate/panel_rei_brut.parquet 425 727 x 1 557 
#          data/intermediate/panel_rei.parquet 419 835 x 1549 dont 36 193 com uniques  


# Setup ----
library(here)
library(data.table)
library(arrow)
library(dplyr)

int   <- here("data", "raw", "parquet")
out <- here("data", "intermediate")

# 1. Empiler les données rei ----
standardise_idcom <- function(dt, yr) {
  pad_idcom <- function(x) {
    x <- trimws(as.character(x))
    paste0(strrep("0", pmax(0, 5 - nchar(x))), x)
  }
  dt[, idcom := pad_idcom(idcom)]
  dt[!is.na(idcom) & idcom != "" & idcom != "."]
}

# Traitement année par année -> accumulation en mémoire
fichiers <- sort(list.files(int, pattern = "^REI_", full.names = TRUE))

# Lit, standardise, stocke
panel_list <- list()

for (f in fichiers) {
  yr <- gsub("REI_", "", basename(f))
  
  tryCatch({
    dt <- as.data.table(read_parquet(f))
    # noms de colonnes déjà en minuscule (fait dans convert_rei_to_parquet.R)
    
    # Supprime les colonnes dupliquées (même nom ET mêmes valeurs)
    if (anyDuplicated(names(dt))) {
      noms_dup <- unique(names(dt)[duplicated(names(dt))])
      for (nom in noms_dup) {
        idx <- which(names(dt) == nom)
        identiques <- all(sapply(idx[-1], function(i) identical(dt[[idx[1]]], dt[[i]])))
        if (identiques) {
          message(yr, " : colonne dupliquée identique supprimée -> ", nom,
                  " (", length(idx) - 1, " copie(s) retirée(s))")
          dt[, (idx[-1]) := NULL]
        } else {
          message("ATTENTION ", yr, " : colonnes dupliquées NON identiques -> ", nom,
                  " -- à traiter manuellement")
        }
      }
    }
    
    # nettoie idcom
    dt <- standardise_idcom(dt, yr)
    dt[, annee := as.integer(yr)]
    
    # Force tout en character pour éviter conflits de types entre années
    cols_to_char <- setdiff(names(dt), c("idcom", "annee"))
    dt[, (cols_to_char) := lapply(.SD, as.character), .SDcols = cols_to_char]
    
    # stocke
    panel_list[[yr]] <- dt
    message(yr, " : OK (", nrow(dt), " obs, ", ncol(dt), " cols)")
  }, error = function(e) message("ERREUR ", yr, " : ", conditionMessage(e)))
}

# Assemblage via rbindlist(fill=TRUE)
panel_brut <- rbindlist(panel_list, fill = TRUE, use.names = TRUE)
  # fill = TRUE : remplit NA si colonnes absentes une année 
  # use.names = TRUE : aligne les colonnes spar nom et pas par position 
rm(panel_list); gc(verbose = FALSE)

cat("Observations :", nrow(panel_brut), "\n") # 425 727 
cat("Colonnes     :", ncol(panel_brut), "\n") # 1 557

# Sauvegarde 
write_parquet(panel_brut, file.path(out, "panel_rei_brut"))
rm(panel_brut); gc(verbose = FALSE)
cat("\nSauvegardé : panel_rei_brut\n")


# 2. Clean panel ----
## Setup ----
panel_rei <- as.data.table(read_parquet(file.path(out, "panel_rei_brut")))
communes_redistrictees <- readRDS(file.path(out, "communes_redistrictees"))

## Création de la colonne redistrictee dans panel_rei ----
panel_rei[, redistrictee := as.integer(idcom %in% communes_redistrictees$code_insee)]

cat("Communes redistrictées :", uniqueN(panel_rei[redistrictee == 1, idcom]), "\n") # 2675  
cat("Communes gardées       :", uniqueN(panel_rei[redistrictee == 0, idcom]), "\n") #34 009 

## Investigation des non-matchs
manquantes <- communes_redistrictees[
  !code_insee %in% panel_rei[redistrictee == 1, idcom]
]

if (!any(manquantes$code_insee %in% panel_rei$idcom)) {
  cat("OK : les communes manquantes n'apparaissent nulle part dans le panel REI\n")
} else {
  cat("ATTENTION : certaines communes manquantes sont présentes dans le panel sous redistrictee == 0 -- à investiguer\n")
}

print(unique(manquantes$mod))
# certaines communes du référentiel peuvent n'avoir jamais figuré dans le panel REI
# (ex. fusion antérieure à la première année couverte, commune trop éphémère pour
# avoir eu sa propre fiscalité enregistrée)

## Renommages ZT -> CV -> QV ----
# Crée les colonnes manquantes si absentes
for (col in c("wc12qv", "wc12cv", "wc12zt",
              "we12qv", "we12cv", "we12zt",
              "wr12qv", "wr12cv", "wr12zt",
              "wd12cv", "wd12zt")) {
  if (!col %in% names(panel_rei)) panel_rei[, (col) := NA_character_]
}

# WC12 : ZT (2014-2015) -> CV (2016-2017) -> QV (2018+)
panel_rei[, wc12qv := fcoalesce(wc12qv, wc12cv, wc12zt)]
panel_rei[, c("wc12cv", "wc12zt") := NULL]

# WE12 : ZT (2014-2015) -> CV (2016-2017) -> QV (2018+)
panel_rei[, we12qv := fcoalesce(we12qv, we12cv, we12zt)]
panel_rei[, c("we12cv", "we12zt") := NULL]

# WR12 : ZT (2014-2016) -> CV (2017) -> QV (2018+)
panel_rei[, wr12qv := fcoalesce(wr12qv, wr12cv, wr12zt)]
panel_rei[, c("wr12cv", "wr12zt") := NULL]

# WD12 : ZT (2014-2015) -> CV (2016) -> supprimé 2021
# On garde sous le nom final wd12cv (NA après 2020)
panel_rei[, wd12cv := fcoalesce(wd12cv, wd12zt)]
panel_rei[, wd12zt := NULL]

## Renommage CM -> CMA France ----
# CMDFREG (2014-2020) -> CMAFRDFREG (2021+)
if ("cmdfreg" %in% names(panel_rei) & !"cmafrdfreg" %in% names(panel_rei)) {
  setnames(panel_rei, "cmdfreg", "cmafrdfreg")
} else if ("cmdfreg" %in% names(panel_rei) & "cmafrdfreg" %in% names(panel_rei)) {
  panel_rei[, cmafrdfreg := fcoalesce(cmafrdfreg, cmdfreg)]
  panel_rei[, cmdfreg := NULL]
}

# CMDFRGE (2018-2020) -> CMAFRDFRGE (2021+)
if ("cmdfrge" %in% names(panel_rei) & !"cmafrdfrge" %in% names(panel_rei)) {
  setnames(panel_rei, "cmdfrge", "cmafrdfrge")
} else if ("cmdfrge" %in% names(panel_rei) & "cmafrdfrge" %in% names(panel_rei)) {
  panel_rei[, cmafrdfrge := fcoalesce(cmafrdfrge, cmdfrge)]
  panel_rei[, cmdfrge := NULL]
}

## Filtre Corse et DROM-COM + St-martin mal codé ----
is_corse_dom <- function(idcom) {
  substr(idcom, 1, 2) %in% c("2A", "2B", "97")
} #substr : test l'appartenance des 2 premiers caractères de idcom à "2A", "2B", "97"

panel_rei <- panel_rei[!is_corse_dom(idcom)]

# Exclusion manuelle : codes erronés correspondant à Saint-Martin 
# 09777, 09788 : mal codés sous préfixe Ariège (09) dans la source REI,
# alors qu'ils représentent en réalité Saint-Martin (COM, normalement 977xx)
panel_rei <- panel_rei[!idcom %in% c("09777", "09788")]

## Vérifications ----
cat("Doublons idcom x annee:", sum(duplicated(panel_rei[, .(idcom, annee)])), "\n")
cat("Communes uniques dans panel_rei:", uniqueN(panel_rei$idcom), "\n") # 36 193
cat("Observations :", nrow(panel_rei), "\n") # 419 835  
cat("Colonnes     :", ncol(panel_rei), "\n") # 1 549 dû aux renommages!+ ajout colonne redistrictee 

cat("Communes redistrictées :", uniqueN(panel_rei[redistrictee == 1, idcom]), "\n") # 2675 
cat("Communes gardées       :", uniqueN(panel_rei[redistrictee == 0, idcom]), "\n") # 33518 

## Sauvegarde ----
write_parquet(panel_rei, file.path(out, "panel_rei"))
cat("\nSauvegardé : panel_rei\n")

