# convert_rei_to_parquet.R
# Convertit les fichiers REI 2014-2025 (CSV) en parquet
# Input  : data/raw/rei_extracted/REI-*/*.csv
# Output : data/raw/parquet/REI_yr.parquet
#
# Note : pour 2019-2022, les CSV ont des libellés longs comme en-tête
# → mapping libellés → codes courts via le fichier TRACE de chaque année

library(arrow)
library(data.table)
library(readxl)
library(here)

int <- here("data", "raw", "rei_extracted")
out <- here("data", "raw", "parquet")
dir.create(out, recursive = TRUE, showWarnings = FALSE)

data_files <- list(
  "2014" = "REI-2014-fichier-notice-trace/REI-2014-fichier-notice-trace/REI_2014.csv",
  "2015" = "REI-2015-fichier-notice-trace/REI-2015-fichier-notice-trace/REI_2015.csv",
  "2016" = "REI-2016-fichier-notice-trace/REI-2016-fichier-notice-trace/REI_2016.csv",
  "2017" = "REI-2017-fichier-notice-trace/REI-2017-fichier-notice-trace/REI_COMPLET_2017.csv",
  "2018" = "REI-2018-fichier-notice-trace/REI_2018.csv",
  "2019" = "REI-2019-fichier-notice-trace/REI_COMPLET_2019.csv",
  "2020" = "REI-2020-fichier-notice-trace/REI_COMPLET_2020.csv",
  "2021" = "REI-2021-fichier-notice-trace/REI-2021-fichier-notice-trace/REI_2021.csv",
  "2022" = "REI-2022-fichier-notice-trace/REI_2022.csv",
  "2023" = "REI-2023-fichier-notice-trace/REI_2023_V2.csv",
  "2024" = "REI-2024-fichier-notice-trace/REI_2024.csv",
  "2025" = "REI-2025-fichier-notice-trace/REI_2025.csv"
)

trace_files <- list(
  "2019" = "REI-2019-fichier-notice-trace/trace_rei_complet_2019.xlsx",
  "2020" = "REI-2020-fichier-notice-trace/trace_rei_complet_2020.xlsx",
  "2021" = "REI-2021-fichier-notice-trace/REI-2021-fichier-notice-trace/TRACE_REI_2021.xlsx",
  "2022" = "REI-2022-fichier-notice-trace/TRACE_REI_2022.xlsx"
)

# Années dont le CSV a des libellés longs -> mapping via TRACE
annees_libelles <- c("2019", "2020", "2021", "2022")

### Traitement année par année ----
for (yr in names(data_files)) {
  out_file <- file.path(out, paste0("REI_", yr))
  
  # Skip si déjà converti SAUF pour les années à relire via TRACE
  if (file.exists(out_file) && !yr %in% annees_libelles) {
    message(yr, " : déjà converti -> skip"); next
  }
  
  todoc <- file.path(int, data_files[[yr]])
  if (!file.exists(todoc)) { message("INTROUVABLE : ", todoc); next }
  
  tryCatch({
    # Lecture du CSV : commune à TOUTES les années (avant, ça ne se faisait
    # que dans la branche annees_libelles -> dt restait indéfini pour les
    # autres années et R utilisait stats::dt() par collision de nom).
    # sep="," par défaut (valable 2014-2022), repli sur ";" si une seule
    # colonne est détectée (cas 2023-2025).
    dt <- fread(todoc, encoding = "Latin-1", sep = ",", quote = '"', fill = TRUE)
    
    if (ncol(dt) == 1 && grepl(";", names(dt)[1])) {
      message(yr, " : relecture forcée avec sep=';' (', ' donnait 1 seule colonne)")
      dt <- fread(todoc, encoding = "Latin-1", sep = ";", quote = '"', fill = TRUE)
    }
    
    if (yr %in% annees_libelles) {
      trace_path <- file.path(int, trace_files[[yr]])
      trace <- as.data.table(read_excel(trace_path, skip = 1, col_names = FALSE))
      codes <- tolower(as.character(trace[[2]]))
      
      message(yr, " : ", ncol(dt), " cols CSV | ", length(codes), " codes TRACE")
      
      if (ncol(dt) == length(codes)) {
        setnames(dt, codes)
        message(yr, " : renommage OK via TRACE")
      } else {
        message("ATTENTION ", yr, " : écart nb colonnes CSV/TRACE")
      }
    } else {
      # Années sans mapping TRACE : en-têtes du CSV en minuscules, pour
      # rester cohérent avec les années 2019-2022
      setnames(dt, tolower(names(dt)))
    }
    
    write_parquet(dt, out_file)
    rm(dt); gc(verbose = FALSE)
    message(yr, " : OK -> ", basename(out_file))
    
  }, error = function(e) message("ERREUR ", yr, " : ", conditionMessage(e)))
}

message("Termine. Parquets dans : ", out)