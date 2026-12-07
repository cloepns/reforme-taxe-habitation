# build_covariates.R ----
# # Standardise idcom 
# Recup cov + calcule pct 
# Merge les covariates communales
# Filtre corse + DOM
#
# Toutes les données correspondent à la zone géographique en vigueur au 01/01/2014 et au 01/01/2020 
# En revanche, si la plupart des cov = 2012, parfois 2013 
#
# Input  : fichiers INSEE (voir ci-dessous)
# Output : data/intermediate/cov_geo14.parquet : 36 237 communes x 39 variables
#          data/intermediate/cov_geo20.parquet : 34 524 communes x 39 variables

# Setup ----
library(readxl)
library(data.table)
library(arrow)
library(here)

raw <- here("data", "raw", "insee")
out <- here("data", "intermediate")

communes_redistrictees <- readRDS(file.path(out, "communes_redistrictees"))

# Fonctions utilitaires ----
# Lit un XLS INSEE avec en-têtes à la ligne 6 (skip = 5)
read_xls_insee <- function(path, sheet) {
  read_excel(path, sheet = sheet, skip = 5, col_names = TRUE) |>
    as.data.table()
}

# Standardise le code INSEE : trim + pad à 5 caractères
pad_idcom <- function(x) {
  x <- trimws(as.character(x))
  n_zeros <- pmax(0, 5 - nchar(x))
  paste0(strrep("0", n_zeros), x)
}

# Calcule un pourcentage en évitant la division par zéro
pct <- function(num, den) {
  ifelse(is.na(den), NA_real_,
         ifelse(den == 0, 0,
                as.numeric(num) / as.numeric(den) * 100))
}

# Corrige les décimales virgule → point (fichiers INSEE 2020)
fix_dec <- function(x) suppressWarnings(as.numeric(chartr(",", ".", x)))

# Filtre Corse et DOM (harmonisation avec panel_rei)
is_corse_dom <- function(idcom) {
  dep2 <- substr(idcom, 1, 2)
  dep3 <- substr(idcom, 1, 3)
  dep2 %in% c("2A", "2B") | dep3 %in% c("971", "972", "973", "974", "975", "976")
}

# 1. Population + tranches d'âge ----
# --- 2012 ---
pop12 <- read_xls_insee(file.path(raw, "base-cc-evol-struct-pop-2012.xls"),
                        sheet = "COM_2012")
pop12 <- pop12[, .(
  idcom       = pad_idcom(CODGEO),
  pop_tot_12  = as.numeric(P12_POP),
  pop_0014_12 = as.numeric(P12_POP0014),
  pop_1529_12 = as.numeric(P12_POP1529),
  pop_3044_12 = as.numeric(P12_POP3044),
  pop_4559_12 = as.numeric(P12_POP4559),
  pop_6074_12 = as.numeric(P12_POP6074),
  pop_7589_12 = as.numeric(P12_POP7589),
  pop_90p_12  = as.numeric(P12_POP90P)
)]
pop12[, `:=`(
  pct_0014_12 = pct(pop_0014_12, pop_tot_12),
  pct_1529_12 = pct(pop_1529_12, pop_tot_12),
  pct_3044_12 = pct(pop_3044_12, pop_tot_12),
  pct_4559_12 = pct(pop_4559_12, pop_tot_12),
  pct_6074_12 = pct(pop_6074_12, pop_tot_12),
  pct_7589_12 = pct(pop_7589_12, pop_tot_12),
  pct_90p_12  = pct(pop_90p_12,  pop_tot_12)
)]
message("Population 2012 : OK (", nrow(pop12), " communes)")

# --- 2017 ---
pop17 <- fread(file.path(raw, "base-cc-evol-struct-pop-2017.CSV"),
               sep = ";", encoding = "UTF-8")
pop17 <- pop17[, .(
  idcom       = pad_idcom(CODGEO),
  pop_tot_17  = as.numeric(P17_POP),
  pop_0014_17 = as.numeric(P17_POP0014),
  pop_1529_17 = as.numeric(P17_POP1529),
  pop_3044_17 = as.numeric(P17_POP3044),
  pop_4559_17 = as.numeric(P17_POP4559),
  pop_6074_17 = as.numeric(P17_POP6074),
  pop_7589_17 = as.numeric(P17_POP7589),
  pop_90p_17  = as.numeric(P17_POP90P)
)]
pop17[, `:=`(
  pct_0014_17 = pct(pop_0014_17, pop_tot_17),
  pct_1529_17 = pct(pop_1529_17, pop_tot_17),
  pct_3044_17 = pct(pop_3044_17, pop_tot_17),
  pct_4559_17 = pct(pop_4559_17, pop_tot_17),
  pct_6074_17 = pct(pop_6074_17, pop_tot_17),
  pct_7589_17 = pct(pop_7589_17, pop_tot_17),
  pct_90p_17  = pct(pop_90p_17,  pop_tot_17)
)]
message("Population 2017 : OK (", nrow(pop17), " communes)")

# 2. Familles / ménages ----

# --- 2012 ---
fam12 <- read_xls_insee(file.path(raw, "base-cc-coupl-fam-men-2012.xls"),
                        sheet = "COM_2012")
fam12 <- fam12[, .(
  idcom           = pad_idcom(CODGEO),
  nb_men_12       = as.numeric(C12_MEN),
  men_seul_12     = as.numeric(C12_MENPSEUL),
  men_coupsenf_12 = as.numeric(C12_MENCOUPSENF),
  men_coupaenf_12 = as.numeric(C12_MENCOUPAENF),
  men_mono_12     = as.numeric(C12_MENFAMMONO)
)]
fam12[, `:=`(
  pct_men_seul_12     = pct(men_seul_12,     nb_men_12),
  pct_men_coupsenf_12 = pct(men_coupsenf_12, nb_men_12),
  pct_men_coupaenf_12 = pct(men_coupaenf_12, nb_men_12),
  pct_men_mono_12     = pct(men_mono_12,      nb_men_12)
)]
message("Familles 2012 : OK (", nrow(fam12), " communes)")

# --- 2017 ---
fam17 <- read_xls_insee(file.path(raw, "base-cc-coupl-fam-men-2017.xlsx"),
                        sheet = "COM_2017")
fam17 <- fam17[, .(
  idcom           = pad_idcom(CODGEO),
  nb_men_17       = as.numeric(C17_MEN),
  men_seul_17     = as.numeric(C17_MENPSEUL),
  men_coupsenf_17 = as.numeric(C17_MENCOUPSENF),
  men_coupaenf_17 = as.numeric(C17_MENCOUPAENF),
  men_mono_17     = as.numeric(C17_MENFAMMONO)
)]
fam17[, `:=`(
  pct_men_seul_17     = pct(men_seul_17,     nb_men_17),
  pct_men_coupsenf_17 = pct(men_coupsenf_17, nb_men_17),
  pct_men_coupaenf_17 = pct(men_coupaenf_17, nb_men_17),
  pct_men_mono_17     = pct(men_mono_17,      nb_men_17)
)]
message("Familles 2017 : OK (", nrow(fam17), " communes)")

# 3. Filosofi : revenus et pauvreté ----

# --- 2013 ---
filo13 <- read_xls_insee(file.path(raw, "base-cc-filosofi-2013.xls"),
                         sheet = "COM")
filo13 <- filo13[, .(
  idcom        = pad_idcom(as.character(CODGEO)),
  med_nv_13    = suppressWarnings(as.numeric(MED13))
)]
#tp + déciles + revenu disponible = pas pris en compte trop de NA 
message("Filosofi 2013 : OK (", nrow(filo13), " communes)")

# --- 2020 ---
filo20 <- fread(file.path(raw, "base-cc-filosofi-2020.csv"),
                sep = ";", encoding = "UTF-8")
filo20 <- filo20[, .(
  idcom        = pad_idcom(as.character(CODGEO)),
  med_nv_20    = fix_dec(MED20)
)]
#tp + déciles + revenu disponible = pas pris en compte trop de NA 
message("Filosofi 2020 : OK (", nrow(filo20), " communes)")

# 4. Logement : séries historiques ----

# --- 2012 ---
log12_raw <- fread(file.path(raw, "base-cc-serie-historique_2012.csv"),
                   sep = ";", encoding = "UTF-8")
log12 <- log12_raw[, .(
  idcom     = pad_idcom(CODGEO),
  nb_log_12 = as.numeric(P12_LOG),
  nb_rp_12  = as.numeric(P12_RP),
  nb_rs_12  = as.numeric(P12_RSECOCC),
  nb_vac_12 = as.numeric(P12_LOGVAC)
)]
log12[, `:=`(
  pct_rp_12  = pct(nb_rp_12,  nb_log_12),
  pct_rs_12  = pct(nb_rs_12,  nb_log_12),
  pct_vac_12 = pct(nb_vac_12, nb_log_12)
)]
message("Logement 2012 : OK (", nrow(log12), " communes)")

# --- 2017 ---
log17_raw <- fread(file.path(raw, "base-cc-serie-historique-2017.CSV"),
                   sep = ";", encoding = "UTF-8")
log17 <- log17_raw[, .(
  idcom     = pad_idcom(CODGEO),
  nb_log_17 = as.numeric(P17_LOG),
  nb_rp_17  = as.numeric(P17_RP),
  nb_rs_17  = as.numeric(P17_RSECOCC),
  nb_vac_17 = as.numeric(P17_LOGVAC)
)]
log17[, `:=`(
  pct_rp_17  = pct(nb_rp_17,  nb_log_17),
  pct_rs_17  = pct(nb_rs_17,  nb_log_17),
  pct_vac_17 = pct(nb_vac_17, nb_log_17)
)]
message("Logement 2017 : OK (", nrow(log17), " communes)")

# 5. Tourisme : hôtels et campings ----

# --- 2015 ---
tour15 <- read_xls_insee(file.path(raw, "base-cc-tourisme-2015.xls"),
                         sheet = "COM")
tour15 <- tour15[, .(
  idcom          = pad_idcom(CODGEO),
  nb_hotel_15    = as.numeric(HT15),
  nb_ch_hotel_15 = as.numeric(HTCH15),
  nb_camping_15  = as.numeric(CPG15),
  nb_emp_camp_15 = as.numeric(CPGE15)
)]
message("Tourisme 2015 : OK (", nrow(tour15), " communes)")

# --- 2020 ---
tour20 <- read_xls_insee(file.path(raw, "base-cc-tourisme-2020.xlsx"),
                         sheet = "COM")
tour20 <- tour20[, .(
  idcom          = pad_idcom(CODGEO),
  nb_hotel_20    = as.numeric(HT20),
  nb_ch_hotel_20 = as.numeric(HTCH20),
  nb_camping_20  = as.numeric(CPG20),
  nb_emp_camp_20 = as.numeric(CPGE20)
)]
message("Tourisme 2020 : OK (", nrow(tour20), " communes)")

# 6. Taux de chômage localisé (TCL) : département ----
tcl <- read_excel(file.path(raw, "sl_etc_2025T4.xls"),
                  sheet = "Département", skip = 3) |>
  as.data.table()

tcl <- tcl[1:101]

# Moyenne annuelle des 4 trimestres
tcl[, txcho_12 := rowMeans(.SD, na.rm = TRUE),
    .SDcols = c("T1_2012", "T2_2012", "T3_2012", "T4_2012")]
tcl[, txcho_17 := rowMeans(.SD, na.rm = TRUE),
    .SDcols = c("T1_2017", "T2_2017", "T3_2017", "T4_2017")]
tcl <- tcl[, .(dep = Code, txcho_12, txcho_17)]
message("TCL : OK (", nrow(tcl), " départements)")

# Distribue le taux départemental aux communes (préfixe 2 chiffres suffit,
# les DOM seront de toute façon filtrés avant la sauvegarde finale)
pop12[, dep := substr(idcom, 1, 2)]
pop12 <- merge(pop12, tcl[, .(dep, txcho_12)], by = "dep", all.x = TRUE)
pop12[, dep := NULL]

pop17[, dep := substr(idcom, 1, 2)]
pop17 <- merge(pop17, tcl[, .(dep, txcho_17)], by = "dep", all.x = TRUE)
pop17[, dep := NULL]

# 7. Merge et sauvegarde ----
# Géographie 2014 (millésimes 2012/2013/2015)
cov_geo14 <- Reduce(function(a, b) merge(a, b, by = "idcom", all = TRUE),
                    list(pop12, fam12, filo13, log12, tour15))

cov_geo14[, redistrictee := as.integer(idcom %in% communes_redistrictees$code_insee)]
cov_geo14 <- cov_geo14[!is_corse_dom(idcom)]

cat("\nCovariates geo14 :", uniqueN(cov_geo14$idcom), "communes x", ncol(cov_geo14), "variables\n")
  #36 237 communes x 39 variables

write_parquet(cov_geo14, file.path(out, "cov_geo14"))
message("Sauvegardé : cov_geo14")

# Géographie 2020 (millésimes 2017/2020) 
cov_geo20 <- Reduce(function(a, b) merge(a, b, by = "idcom", all = TRUE),
                    list(pop17, fam17, filo20, log17, tour20))

cov_geo20[, redistrictee := as.integer(idcom %in% communes_redistrictees$code_insee)]
cov_geo20 <- cov_geo20[!is_corse_dom(idcom)]

cat("\nCovariates geo20 :", uniqueN(cov_geo20$idcom), "communes x", ncol(cov_geo20), "variables\n")
  # 34 524 communes x 39 variables
write_parquet(cov_geo20, file.path(out, "cov_geo20"))
message("Sauvegardé : cov_geo20")

