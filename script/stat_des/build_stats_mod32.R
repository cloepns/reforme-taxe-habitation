# build_stats_mod32 ----
# Statistiques descriptives sur les communes fusionnées entre 2014 et 2025
# Objectif : caractériser les communes exclues du panel du fait d'une fusion
# Seules les communes nouvelles (mod 32) sont retenues, 98,9% des mouvements concernés
# Commentaires des graphiques dans readme/commentaires_graphiques_mod32
# Input  : data/intermediate/cov_geo14.parquet
#          data/raw/insee/v_mvt_commune_2025.csv
# Output : output/stats_mod32

library(arrow)
library(data.table)
library(ggplot2)
library(sf)
library(knitr)
library(kableExtra)
library(patchwork)
library(here)
library(rnaturalearthdata)
library(dplyr)
library(ggrepel)

int    <- here("data", "intermediate")
stats_mod32 <- here("output", "stats_mod32")
dir.create(stats_mod32, showWarnings = FALSE)

# Style commun ----
caption_insee <- "Source : INSEE"
theme_base <- theme_minimal() +
  theme(plot.title   = element_text(size=12, face="bold"),
        plot.caption = element_text(hjust=1, size=8, color="gray50"),
        plot.background = element_rect(fill="white", color=NA),
        panel.background = element_rect(fill="#EBEBEB", color=NA))

# Chargement ----
cov_geo14 <- open_dataset(file.path(int, "cov_geo14")) |>
  collect() |>
  as.data.table()
mvt_brut               <- fread(here("data", "raw", "insee", "v_mvt_commune_2025.csv"), encoding = "UTF-8")
setnames(mvt_brut, tolower(names(mvt_brut)))
mvt_brut[, date_eff := as.Date(date_eff)]
mvt_brut[, year     := as.integer(format(date_eff, "%Y"))]

# Merge
# Ajout de mod/year depuis le référentiel des mouvements (NA pour redistrictee==0)
communes_redistrictees <- readRDS(file.path(int, "communes_redistrictees"))
cov_geo14 <- merge(cov_geo14,
                   communes_redistrictees[, .(idcom = code_insee, mod, year)],
                   by = "idcom", all.x = TRUE)

## Répartition par type d'évènements
nrow(cov_geo14)
distrib_mod <- cov_geo14[, .N, by = mod]
distrib_mod
# 32 : Commune nouvelle  2638 ((98,6%) des mouvements)
# 34 : Transformation de fusion association en fusion simple : 15
# 41 : changement de département : changement d'idcom : 4
# 21 : Rétablissement : 16

# Conserve stables (redistrictee==0) + mod32 uniquement, pour tout le script ----
cov_geo14 <- cov_geo14[redistrictee == 0 | mod == 32]

# Télécharge les coordonnées des communes (COG INSEE)
# Source : https://public.opendatasoft.com
options(timeout = 300)

communes_coords <- fread(
  "https://public.opendatasoft.com/api/explore/v2.1/catalog/datasets/georef-france-commune/exports/csv?delimiter=%3B&lang=fr&rows=-1&select=com_code,geo_point_2d",
  sep = ";", encoding = "UTF-8"
)

# Sépare latitude et longitude
communes_coords[, c("lat", "lon") := tstrsplit(geo_point_2d, ",", fixed = TRUE)]
communes_coords[, lat := as.numeric(trimws(lat))]
communes_coords[, lon := as.numeric(trimws(lon))]
communes_coords[, idcom := com_code]
communes_coords[, c("com_code", "geo_point_2d") := NULL]

# Merge avec cov_geo14 (carto = pour cartes 1 et 2, stables + mod32)
carto <- merge(cov_geo14[, .(idcom, redistrictee)],
               communes_coords, by = "idcom", all.x = TRUE)

# Merge avec année (carto_annee = pour carte 3, mod32 uniquement puisque seules
# les communes fusionnées ont une année d'événement)
carto_annee <- merge(cov_geo14[redistrictee == 1, .(idcom, year)],
                      communes_coords, by = "idcom", all.x = TRUE)

# Fond de carte France
france <- rnaturalearth::ne_countries(country = "France",
                                      scale = "medium",
                                      returnclass = "sf")

deps <- st_read("https://raw.githubusercontent.com/gregoiredavid/france-geojson/master/departements-version-simplifiee.geojson")

# Préparation covariates ----
cols_filo <- c("d1_nv_13","d9_nv_13","rd_nv_13","tp60_13","tp60_m30_13","tp60_3039_13",
               "tp60_4049_13","tp60_5059_13","tp60_6074_13","tp60_75p_13","tp60_loc_13")
cov_geo14[, (cols_filo) := NULL]

cov_geo14[, dep           := substr(idcom, 1, 2)]

# variables tourisme plus pertinentes
cov_geo14[, hotel_p1000   := round(nb_hotel_15    / pop_tot_12 * 1000, 2)]
cov_geo14[, camping_p1000 := round(nb_camping_15  / pop_tot_12 * 1000, 2)]
cov_geo14[, ch_hotel_p1000 := round(nb_ch_hotel_15 / pop_tot_12 * 1000, 1)]
cov_geo14[, emp_camp_p1000 := round(nb_emp_camp_15 / pop_tot_12 * 1000, 1)]

# éviter que les outliers ne dominent 
cov_geo14[, ln_hotel_p1000   := log1p(hotel_p1000)]
cov_geo14[, ln_camping_p1000 := log1p(camping_p1000)]
cov_geo14[, ln_ch_hotel_p1000 := log1p(ch_hotel_p1000)]
cov_geo14[, ln_emp_camp_p1000 := log1p(emp_camp_p1000)]

cov_geo14[, c("nb_hotel_15","nb_ch_hotel_15","nb_camping_15","nb_emp_camp_15") := NULL]

# Tableau de balance : stables (redistrictee==0) vs mod32 ----
cols_stats <- setdiff(names(cov_geo14), c("idcom","redistrictee","dep","mod","mod_label","year"))

stats_mean <- cov_geo14[, lapply(.SD, function(x) round(mean(x,   na.rm=TRUE), 1)), by=redistrictee, .SDcols=cols_stats]
stats_med  <- cov_geo14[, lapply(.SD, function(x) round(median(x, na.rm=TRUE), 1)), by=redistrictee, .SDcols=cols_stats]
stats_sd   <- cov_geo14[, lapply(.SD, function(x) round(sd(x,     na.rm=TRUE), 1)), by=redistrictee, .SDcols=cols_stats]

t_mean <- transpose(stats_mean, keep.names="variable", make.names="redistrictee")
t_med  <- transpose(stats_med,  keep.names="variable", make.names="redistrictee")
t_sd   <- transpose(stats_sd,   keep.names="variable", make.names="redistrictee")
setnames(t_mean, c("variable","mean_gardees","mean_redist"))
setnames(t_med,  c("variable","med_gardees", "med_redist"))
setnames(t_sd,   c("variable","sd_gardees",  "sd_redist"))
stats_tab <- Reduce(function(a,b) merge(a,b,by="variable"), list(t_mean,t_med,t_sd))

labels_all <- c(
  pop_tot_12="Population totale", pop_0014_12="Pop. 0-14 ans",
  pop_1529_12="Pop. 15-29 ans", pop_3044_12="Pop. 30-44 ans",
  pop_4559_12="Pop. 45-59 ans", pop_6074_12="Pop. 60-74 ans",
  pop_7589_12="Pop. 75-89 ans", pop_90p_12="Pop. 90 ans et +",
  pct_0014_12="% 0-14 ans", pct_1529_12="% 15-29 ans",
  pct_3044_12="% 30-44 ans", pct_4559_12="% 45-59 ans",
  pct_6074_12="% 60-74 ans", pct_7589_12="% 75-89 ans", pct_90p_12="% 90 ans et +",
  nb_men_12="Nb ménages", men_seul_12="Ménages seuls",
  men_coupsenf_12="Couples sans enfant", men_coupaenf_12="Couples avec enfant(s)",
  men_mono_12="Familles monoparentales",
  pct_men_seul_12="% ménages seuls", pct_men_coupsenf_12="% couples sans enfant",
  pct_men_coupaenf_12="% couples avec enfant(s)", pct_men_mono_12="% monoparentales",
  nb_log_12="Nb logements", nb_rp_12="Résidences principales",
  nb_rs_12="Résidences secondaires", nb_vac_12="Logements vacants",
  pct_rp_12="% résidences principales", pct_rs_12="% résidences secondaires",
  pct_vac_12="% logements vacants",
  txcho_12="Taux de chômage (%)", med_nv_13="Médiane niveau de vie (€)",
  hotel_p1000="Hôtels pour 1 000 hab.", ch_hotel_p1000="Chambres hôtel pour 1 000 hab.",
  camping_p1000="Campings pour 1 000 hab.", emp_camp_p1000="Emplacements camping pour 1 000 hab."
)

vars_pct <- c("pct_0014_12","pct_1529_12","pct_3044_12","pct_4559_12","pct_6074_12",
              "pct_7589_12","pct_90p_12","pct_men_seul_12","pct_men_coupsenf_12",
              "pct_men_coupaenf_12","pct_men_mono_12","pct_rp_12","pct_rs_12","pct_vac_12","txcho_12")

fmt <- function(x) trimws(format(x, big.mark=" ", scientific=FALSE))

build_tab <- function(val_col) {
  tab <- stats_tab[variable %in% names(labels_all)][match(names(labels_all), variable)]
  tab[, variable := labels_all[variable]]
  g <- tab[[paste0(val_col,"_gardees")]]; r <- tab[[paste0(val_col,"_redist")]]
  sg <- tab[["sd_gardees"]]; sr <- tab[["sd_redist"]]
  dv <- ifelse(names(labels_all) %in% vars_pct, round(r-g,1), round((r-g)/abs(g)*100,1))
  dl <- ifelse(names(labels_all) %in% vars_pct,
               paste0(ifelse(dv>0,"+",""),dv," pts"),
               paste0(ifelse(dv>0,"+",""),dv," %"))
  data.table(
    variable   = tab$variable,
    gardees    = paste0(fmt(g)," <span style='color:gray;font-size:10px'>(",fmt(sg),")</span>"),
    redistr    = paste0(fmt(r)," <span style='color:gray;font-size:10px'>(",fmt(sr),")</span>"),
    difference = dl
  )
}

make_kable <- function(tab, titre) {
  rows_bold <- which(tab$variable %in% c("Population totale","Nb ménages","Nb logements"))
  tab |>
    kable(col.names=c("Variable","Stables","Fusionnées (mod32)","Différence"),
          caption=titre, align=c("l","r","r","r"), escape=FALSE, format="html") |>
    kable_styling(bootstrap_options=c("striped","hover","condensed"), full_width=FALSE, font_size=12) |>
    pack_rows("POPULATION",              1,15, bold=TRUE, color="white", background="#2C3E50") |>
    pack_rows("Effectifs",               1, 8, bold=TRUE, color="#2C3E50") |>
    pack_rows("Structure (%)",           9,15, bold=TRUE, color="#2C3E50") |>
    pack_rows("MÉNAGES",                16,24, bold=TRUE, color="white", background="#2C3E50") |>
    pack_rows("Effectifs",              16,20, bold=TRUE, color="#2C3E50") |>
    pack_rows("Structure (%)",          21,24, bold=TRUE, color="#2C3E50") |>
    pack_rows("LOGEMENT",               25,31, bold=TRUE, color="white", background="#2C3E50") |>
    pack_rows("Effectifs",              25,28, bold=TRUE, color="#2C3E50") |>
    pack_rows("Structure (%)",          29,31, bold=TRUE, color="#2C3E50") |>
    pack_rows("MARCHÉ DU TRAVAIL & REVENUS", 32,33, bold=TRUE, color="white", background="#2C3E50") |>
    pack_rows("TOURISME (pour 1 000 hab.)",  34,37, bold=TRUE, color="white", background="#2C3E50") |>
    row_spec(rows_bold, bold=TRUE)
}

tab_mean <- build_tab("mean")
tab_med  <- build_tab("med")
make_kable(tab_mean, "Moyennes (écart-type) — communes stables vs fusionnées (mod32)") |>
  save_kable(file.path(stats_mod32,"tableau_moyennes.html"), self_contained=TRUE)
make_kable(tab_med, "Médianes (écart-type) — communes stables vs fusionnées (mod32)") |>
  save_kable(file.path(stats_mod32,"tableau_medianes.html"), self_contained=TRUE)
cat("Tableaux sauvegardés\n")

# Graphiques de comparaison stables vs mod32 ----

# Bar : distribution par tranche de population
cov_geo14[, tranche := fcase(
  pop_tot_12 < 200,    "< 200",
  pop_tot_12 < 500,    "200-500",
  pop_tot_12 < 1000,   "500-1000",
  pop_tot_12 < 5000,   "1000-5000",
  pop_tot_12 < 10000,  "5000-10000",
  pop_tot_12 >= 10000, "> 10000"
)]
distrib_pop <- cov_geo14[!is.na(tranche), .(.N), by=.(tranche,redistrictee)]
distrib_pop[, pct   := round(N/sum(N)*100,1), by=redistrictee]
distrib_pop[, groupe := ifelse(redistrictee==1,"Communes fusionnées (mod32)","Communes stables")]
distrib_pop[, tranche := factor(tranche, levels=c("< 200","200-500","500-1000","1000-5000","5000-10000","> 10000"))]

p_tranche <- ggplot(distrib_pop, aes(x=tranche, y=pct, fill=groupe)) +
  geom_bar(stat="identity", position="dodge") +
  geom_text(aes(label=paste0(pct,"%")), position=position_dodge(0.9), vjust=-0.5, size=3) +
  scale_fill_manual(values=c("Communes stables"="#7FCDBB","Communes fusionnées (mod32)"="#225EA8")) +
  labs(title="Distribution par tranche de population — fusionnées (mod32) vs stables",
       x="Nombre d'habitants", y="Part du groupe (%)", fill=NULL, caption=caption_insee) +
  theme_base +
  theme(legend.position=c(0.8,0.8),
        plot.caption = element_text(hjust=1, size=9, color="gray50"))

ggsave(file.path(stats_mod32,"distrib_pop_fus_stables.png"), p_tranche, width=10, height=6, dpi=150)

# Scatter : RS vs part fusionnées (mod32) par département
rs_dep <- cov_geo14[,.(pct_rs_moy=mean(pct_rs_12,na.rm=TRUE),
                       pct_redistr=round(sum(redistrictee)/.N*100,1)), by=dep]

p_scatter <- ggplot(rs_dep, aes(x=pct_rs_moy, y=pct_redistr)) +
  geom_point(alpha=0.7, color="#E74C3C", size=2) +
  geom_smooth(method="lm", se=TRUE, color="#3498DB") +
  geom_text(aes(label=dep), size=2.5, vjust=-0.8) +
  labs(title="Résidences secondaires vs part de communes fusionnées (mod32) par département",
       x="% résidences secondaires moyen (2012)",
       y="% communes fusionnées (mod32)", caption=caption_insee) +
  theme_base
ggsave(file.path(stats_mod32,"scatter_rs_redistr.png"), p_scatter, width=9, height=7, dpi=150)

# Conserve le mod32 uniquement pour cartes et graphiques ----
cov_geo14 <- cov_geo14[mod == 32]

# Cartes  ----

# Carte 1 : points fusionnées
p_carte <- ggplot() +
  geom_sf(data=france, fill="#EBEBEB", color="#CCCCCC", linewidth=0.3) +
  geom_sf(data=deps,   fill=NA, color="#AAAAAA", linewidth=0.2) +
  geom_point(data=carto[!is.na(lat) & redistrictee==1],
             aes(x=lon, y=lat), color="#0C2CB4", alpha=0.7, size=1) +
  coord_sf(xlim=c(-5,10), ylim=c(41,52)) +
  labs(title="Localisation des communes fusionnées",
       subtitle="2014 - 2025", caption=caption_insee, x=NULL, y=NULL) +
  theme_void() +
  theme(plot.background = element_rect(fill="white", color=NA),
        plot.title    = element_text(size=11, face="bold", hjust=0.5),
        plot.subtitle = element_text(size=9, hjust=0.5),
        plot.caption = element_text(hjust=1.25, size=9, color="gray50",
                                    margin=margin(b=15, r=10)))
        
ggsave(file.path(stats_mod32,"com_fus.png"), p_carte, width=10, height=8, dpi=150)

# Carte 2 : choroplèthe

p_choro <- ggplot(deps_choro) +
  geom_sf(aes(fill=n_redist), color="grey", linewidth=0.3) +
  geom_label_repel(data=deps_label, aes(x=X, y=Y, label=label),
                   size=4, fontface="bold", lineheight=0.9, color="black",
                   fill=alpha("white",0.6), label.size=0,
                   max.overlaps=Inf,          # <- force l'affichage de toutes les étiquettes
                   box.padding=0.4,           # <- espace autour de chaque étiquette
                   seed=42) +                 # <- pour un résultat reproductible d'un run à l'autre
  scale_fill_distiller(palette="YlGnBu", direction=1,
                       name="Nb\nfusionnées", na.value="#f0f0f0") +
  labs(title="Nombre de communes fusionnées\npar département",
       subtitle="2014 - 2025", caption=caption_insee) +
  theme_void() +
  theme(plot.background = element_rect(fill="white", color=NA),
        plot.title    = element_text(size=11, face="bold", hjust=0.5),
        plot.subtitle = element_text(size=9, hjust=0.5),
        plot.caption = element_text(hjust=1.25, size=9, color="gray50",
                                    margin=margin(b=15, r=10)),
        legend.position="right",
        legend.title = element_text(size=13, face="bold"),
        legend.text  = element_text(size=11),
        legend.key.size = unit(1.1, "cm"))

ggsave(file.path(stats_mod32,"dep_fus.png"), p_choro, width=10, height=8, dpi=200)

p_annee_carte <- ggplot() +
  geom_sf(data=deps, fill="#F5F5F5", color="#CCCCCC", linewidth=0.2) +
  geom_point(data=carto_annee[!is.na(lat)], aes(x=lon, y=lat),
             color="#0C2CB4", alpha=0.5, size=0.5) +
  coord_sf(xlim=c(-5,10), ylim=c(41,52)) +
  facet_wrap(~year, ncol=3) +   # <- 4 → 3
  labs(title="Localisation des communes fusionnées par année", caption=caption_insee, x=NULL, y=NULL) +
  theme_void() +
  theme(plot.background = element_rect(fill="white", color=NA),
        plot.title  = element_text(size=11, face="bold", hjust=0.5),
        plot.caption = element_text(hjust=1, size=9, color="gray50",
                                    margin=margin(b=15, r=10)),
        strip.text  = element_text(size=20, face="bold"))

ggsave(file.path(stats_mod32,"com_fus_annee.png"), p_annee_carte, width=11, height=13, dpi=200)   # <- 14x10 → 11x13

# Graphiques sur les mouvements ----

# Bar : Nb communes absorbées par commune absorbante
mvt32 <- mvt_brut[mod == 32 & year >= 2014]

absorption <- mvt32[com_av != com_ap, .N, by = .(com_ap, date_eff)]
setnames(absorption, "N", "nb_absorbees")
distrib <- absorption[, .N, by = nb_absorbees][order(nb_absorbees)]
distrib[, pct := round(N / sum(N) * 100, 1)]

p_absorp <- ggplot(distrib, aes(x=factor(nb_absorbees), y=pct)) +
  geom_bar(stat="identity", fill="#0C2CB4") +
  geom_text(aes(label=paste0(pct,"%")), vjust=-0.5, size=3) +
  labs(title="Distribution du nombre de communes absorbées par commune absorbante",
       x="Nb de communes absorbées", y="% des communes absorbantes",
       caption=caption_insee) +
  theme_base +
  theme(plot.caption = element_text(hjust=1, size=9, color="gray50"))

ggsave(file.path(stats_mod32,"distrib_absorbees.png"), p_absorp, width=8, height=5, dpi=150)

# Bar : évolution temporelle (mod32 uniquement, donc toutes les lignes ont une année)
p_annee_bar <- ggplot(cov_geo14[, .N, by = year], aes(x=year, y=N)) +
  geom_bar(stat="identity", fill="#0C2CB4", alpha=0.8) +
  geom_text(aes(label=N), vjust=-0.5, size=3) +
  labs(title="Nombre de communes fusionnées par année",
       x="Année", y="Nombre de communes", caption=caption_insee) +
  scale_x_continuous(breaks=2014:2025) +
  theme_base +
  theme(axis.text.x  = element_text(angle=45, hjust=1),
        plot.caption  = element_text(hjust=1, size=9, color="gray50"))
ggsave(file.path(stats_mod32,"distrib_fus_annee_bar.png"), p_annee_bar, width=10, height=5, dpi=150)

cat("\nToutes les figures sauvegardées dans :", stats_mod32, "\n")
