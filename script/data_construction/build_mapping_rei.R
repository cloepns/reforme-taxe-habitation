# build_mapping_rei.R 
# Construit la table des non-matchs à partir de l'inventaire REI
# Input : data/intermediate/inventaire_variables_rei.rds
# Output : data/intermediate/mapping_rei.rds

# Setup ----
library(data.table)
library(here)

int <- here("data", "intermediate")

panel <- readRDS(file.path(int, "inventaire_variables_rei"))

# Statut par rapport à 2023 ----
panel[, present_2023  := as.integer(any(annee == 2023)), by = code]
panel[, present_other := as.integer(any(annee != 2023)), by = code]

panel[, statut := fcase(
  present_2023 == 1 & present_other == 1, "MATCH",
  present_2023 == 1 & present_other == 0, "ONLY_2023",
  present_2023 == 0 & present_other == 1, "ONLY_OTHER"
)]

panel[, c("present_2023", "present_other") := NULL]

# Info temporelle ----
panel[, first_year   := min(annee),    by = code]
panel[, last_year    := max(annee),    by = code]
panel[, libelle_last := libelle[.N],   by = code]

# Années manquantes ----
setorder(panel, code, annee)
panel[, gap        := annee - shift(annee, 1), by = code]
panel[, real_break := as.integer(!is.na(gap) & gap > 1)]
panel[, has_break  := max(real_break), by = code]

missing_years <- panel[real_break == 1, {
  prev_yr  <- annee - gap
  miss_yrs <- mapply(\(a, b) seq(a + 1, b - 1), prev_yr, annee, SIMPLIFY = FALSE)
  list(years_breaks = paste(unlist(miss_yrs), collapse = "-"))
}, by = code]

panel <- merge(panel, missing_years, by = "code", all.x = TRUE)
panel[is.na(years_breaks), years_breaks := ""]
panel[, c("gap", "real_break") := NULL]

# Thématique ----
panel[, theme := fcase(
  grepl("TVA",          libelle_last), "TVA",
  grepl("TSE",          libelle_last), "TSE",
  grepl("ZFU|ZRU|CFE",  libelle_last), "CFE",
  grepl("GEMAPI",       libelle_last), "GEMAPI",
  grepl("CVAE",         libelle_last), "CVAE",
  grepl("TH",           libelle_last), "TH",
  default = "AUTRES"
)]

# 1 ligne par code ----
mapping <- unique(
  panel[, .(code, libelle_last, statut, theme,
            first_year, last_year, has_break, years_breaks)]
)
setorder(mapping, statut, code)

# Stats ----
cat("\n--- Statistiques ---\n")
cat("MATCH        :", nrow(mapping[statut == "MATCH"]),      "\n") # 1100
cat("ONLY_OTHER   :", nrow(mapping[statut == "ONLY_OTHER"]), "\n") # 452
cat("ONLY_2023    :", nrow(mapping[statut == "ONLY_2023"]),  "\n") # 4
cat("Avec rupture :", nrow(mapping[has_break == 1]),         "\n") # 27

# Garder non-matchs uniquement ----
mapping <- mapping[statut != "MATCH"]

# Sauvegarde ----
saveRDS(mapping, file.path(int, "mapping_rei")) # 456
cat("\nSauvegardé : mapping_rei (", nrow(mapping), "obs )\n")
ncol(mapping)