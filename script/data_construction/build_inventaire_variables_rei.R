# build_inventaire_variables_rei.R
# Extrait code + libellé de chaque année 2014-2025 fichiers trace
# Input : data/raw/TRACE_REI_{année}.xlsx (2014--2025)
# Output : data/intermediate/inventaire_variables_rei.rds 

# Setup ----
library(readxl)
library(data.table)
library(stringi) # Unicode normalisation
library(here)

rei <- here("data", "raw", "rei_extracted")
out <- here("data", "intermediate")

# Normaliser le code ----
clean_code <- function(x) {
  x |>
    stri_trans_toupper() |> # mets en majuscules 
    stri_trim_both() |> # supprime les espaces 
    (\(x) gsub("\u00A0|\t| ", "", x))() |> # formate: espaces classiques & autres 
    stri_trans_nfc() # gère les accents 
}

# Fichiers trace par année ----
trace_files <- list(
  "2014" = list(fname = "REI_2014.xlsx",                cols = c("A", "B"), extra_dir = TRUE),
  "2015" = list(fname = "REI_2015.xlsx",                cols = c("A", "B"), extra_dir = TRUE),
  "2016" = list(fname = "REI_2016.xlsx",                cols = c("A", "B"), extra_dir = TRUE),
  "2017" = list(fname = "trace_rei_complet_2017.xlsx",  cols = c("B", "D"), extra_dir = TRUE),
  "2018" = list(fname = "trace_rei_complet_2018.xlsx",  cols = c("B", "D"), extra_dir = FALSE),
  "2019" = list(fname = "trace_rei_complet_2019.xlsx",  cols = c("B", "D"), extra_dir = FALSE),
  "2020" = list(fname = "trace_rei_complet_2020.xlsx",  cols = c("B", "D"), extra_dir = FALSE),
  "2021" = list(fname = "TRACE_REI_2021.xlsx",          cols = c("B", "D"), extra_dir = TRUE),
  "2022" = list(fname = "TRACE_REI_2022.xlsx",          cols = c("B", "D"), extra_dir = FALSE),
  "2023" = list(fname = "TRACE_REI_2023_V2.xlsx",       cols = c("B", "D"), extra_dir = FALSE),
  "2024" = list(fname = "TRACE_REI_2024.xlsx",          cols = c("B", "D"), extra_dir = FALSE),
  "2025" = list(fname = "TRACE_REI_2025.xlsx",          cols = c("B", "D"), extra_dir = FALSE)
)


# Extraction ----
read_trace <- function(yr, info) {
  # yr & info : 2 noms choisis 
  # l'appel de Map qui pointera ce que yr & info conitennent 
  
  # Etape A : trouver le fichier  
  dossier_annee <- paste0("REI-", yr, "-fichier-notice-trace")
  if (isTRUE(info$extra_dir)) {
    path <- file.path(rei, dossier_annee, dossier_annee, info$fname)
  } else {
    path <- file.path(rei, dossier_annee, info$fname)
  }
  
  if (!file.exists(path)) {
    message("INTROUVABLE : ", path)
    return(NULL)
  }
  
  col_idx <- which(LETTERS %in% info$cols)
  # quelles positions dans LETTERS(l'alphabet) se trouvent B et D : 2 et 4 
  # accès aux colonnes par position car excel fonctionne ainsi 
  
  # Etape B : ouvrir le fichier
  read_excel(path, col_names = FALSE, skip = 1) |>
    # col_names = FALSE : lit la première ligne comme une ligne de données ordinaires 
    # car le nom des colonnes change d'une année sur l'autre
    # mais ce ne sont pas des données donc skip=1
    
    as.data.table() |>
    # datatable permet : df[, colonne := valeur]
    (\(dt) dt[, col_idx, with = FALSE])() |>
    # (\(dt) est une version rapide une fonction inline (sansnomm)
    # supprimer la ligne avec dt <- funtion(...)
    #(\(x) x + 1)(5) : 6 \=fonction; (dt)=valeur; reste spé de la fonction
    setnames(c("code", "libelle")) |>
    (\(dt) dt[!is.na(code) & code != ""])()|>
    # garde uniquement les codes non vides, non NA 
    (\(dt) dt[, code    := clean_code(code)])()|>
    # utilise la fonction définie au dessus 
    (\(dt) dt[, libelle := stri_trans_toupper(stri_trim_both(libelle))])() |> 
    # majuscules (toupper) + enlève espaces (both)
    unique(by = "code") |>
    # supprime les doublons 
    (\(dt) dt[, annee := as.integer(yr)])()
}

panel <- Map(read_trace, names(trace_files), trace_files)|>
  # Map : boucle automatique comme for (i in 1:12)
  Filter(Negate(is.null), x = _) |>
  rbindlist(fill = TRUE) |>
  unique(by = c("code", "annee")) |>
  (\(dt) { setorder(dt, code, annee); dt })()

# Sauvegarde ----
saveRDS(panel, file.path(out, "inventaire_variables_rei"))
message("Sauvegardé : inventaire_variables_rei")