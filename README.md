
<div align="center">

# Effets de la Réforme de la Taxe d’Habitation sur les communes françaises

[![R](https://img.shields.io/badge/R-4.5.2-475569?style=flat-square&logo=r&logoColor=white)](https://cran.r-project.org/bin/windows/base/old/)
[![Status](https://img.shields.io/badge/status-done-64748b?style=flat-square)]()
[![REI](https://img.shields.io/badge/data-REI-475569?style=flat-square)](https://data.economie.gouv.fr/explore/assets/impots-locaux-fichier-de-recensement-des-elements-dimposition-a-la-fiscalite-dir/)
[![INSEE](https://img.shields.io/badge/data-INSEE-475569?style=flat-square)](https://www.insee.fr/fr/statistiques)
[![EPCI](https://img.shields.io/badge/data-EPCI-475569?style=flat-square)]()

Stage de recherche avril-août 2026 — CREST, supervision par Emmanuelle
Taugourdeau

</div>

------------------------------------------------------------------------

## Table des matières

- [Présentation](#présentation)
- [Structure du projet](#structure-du-projet)
- [Prérequis et données](#prérequis-et-données)
- [Exécution](#exécution)
- [Documentation des scripts](#documentation-des-scripts)
  - [Construction de la base](#construction-de-la-base)
    - [Mouvements communes](#mouvements-communes)
    - [Données REI](#données-rei)
    - [Données INSEE](#données-insee)
    - [Panel final](#panel-final)
    - [Panel d’analyse](#panel-danalyse)
  - [Statistiques descriptives](#statistiques-descriptives)
  - [Analyse et régressions](#analyse-et-régressions)
- [Correspondance avec le mémoire](#correspondance-avec-le-mémoire)
- [Citation et licence](#citation-et-licence)

------------------------------------------------------------------------

## Présentation

Ce fichier README a été généré le 07-12-2026 (dernière mise à jour) par
Cloé Penasse (<penassecloe21@gmail.com>).

Ce dépôt contient l’ensemble du travail mené pour étudier les effets de
la réforme de la taxe d’habitation (TH) sur les communes françaises : de
la construction du panel communal **2014—2025** jusqu’aux analyses
économétriques.

L’analyse mobilise les données **REI** (Recensement des Éléments
d’Imposition), des **covariables INSEE** (population, revenus médian…),
la base **INSEE “v_mvt_commune_2025”** pour la documentation des
mouvements des communes et la base **“EIMC_CHANGE_2000_2024”** proposée
par **Clémence Tricaud** pour la documentation des mouvements EPCI.

## Structure du projet

**Arborescence des dossiers**

    reforme-taxe-habitation/
    ├── docs/                     # documentation complémentaire (non-matchs REI, commentaires mod32)
    ├── script/
    │   ├── data_construction/    # construction de la base (scripts 1 à 9)
    │   ├── stat_des/             # statistiques descriptives
    │   └── analyse/              # régressions
    ├── data/                     # NON inclus dans le dépôt GitHub
    │   ├── raw/                  # à télécharger sur Zenodo (data_raw.zip)
    │   ├── intermediate/         # généré par les scripts (ou Zenodo, voir Exécution)
    │   └── final/                # généré par les scripts, ou à télécharger sur Zenodo
    └── output/                   # généré par les scripts

## Prérequis et données

- R 4.5.2 et RStudio (ouvrir le projet `reforme-taxe-habitation.Rproj`,
  les chemins sont gérés par `here`)
- Packages :

``` r
install.packages(c(
  # construction de la base
  "arrow", "data.table", "here", "readxl", "stringi", "openxlsx",
  # statistiques descriptives
  "ggplot2", "ggnewscale", "scales", "corrplot", "gridExtra", "sf", "dplyr",
  "knitr", "kableExtra", "patchwork", "rnaturalearth", "rnaturalearthdata", "ggrepel",
  # analyse
  "fixest", "car", "stargazer", "broom", "stringr"
))
```

Toutes les données utilisées sont archivées sur Zenodo : \[DOI\].

- `data_raw.zip` : données sources (REI déjà converties en csv, INSEE,
  mouvements communaux). Dézipper à la racine du projet → crée
  `data/raw/`.
- `data_built.zip` : données construites par le pipeline —
  `data/final/panel_final.parquet`, `data/final/panel_analyse.parquet`,
  `data/intermediate/cov_geo14.parquet`,
  `data/intermediate/communes_redistrictees.rds`. Dézipper à la racine
  du projet → place les fichiers dans les bons dossiers.

> **Extensions de fichiers.** Dans ce README, les fichiers sont désignés
> avec leur extension (`.parquet`, `.rds`) pour indiquer leur format.
> Les scripts les enregistrent et les lisent cependant **sans
> extension** (ex. `data/final/panel_final`). Les fichiers de
> `data_built.zip` sont fournis sous ces mêmes noms, sans extension,
> afin d’être lus directement par les scripts.

**Sources originales** (pour mettre à jour les données) :

| Donnée                                             | Producteur                              | Lien                                                                                                                                                    |
|----------------------------------------------------|-----------------------------------------|---------------------------------------------------------------------------------------------------------------------------------------------------------|
| REI 2014–2025                                      | DGFiP                                   | [data.economie.gouv.fr](https://data.economie.gouv.fr/explore/assets/impots-locaux-fichier-de-recensement-des-elements-dimposition-a-la-fiscalite-dir/) |
| Mouvements des communes (`v_mvt_commune_2025.csv`) | INSEE (Code officiel géographique 2025) | [insee.fr](https://www.insee.fr/fr/information/8377162)                                                                                                 |
| Covariables communales                             | INSEE                                   | [insee.fr](https://www.insee.fr/fr/statistiques)                                                                                                        |
| Mouvements EPCI (EIMC)                             | Clémence Tricaud                        | sur demande                                                                                                                                             |

Pour ajouter une nouvelle année REI depuis la source, la conversion xlsx
→ csv se fait avec la macro
`script/data_construction/ConvertirXlsxEnCsv.bas` (Excel, Windows). Les
chemins des fichiers sont écrits en dur dans la macro : les adapter à sa
propre machine avant usage.

## Exécution

**Option A — reproduire les résultats (rapide)** : télécharger
`data_built.zip` sur Zenodo, le dézipper à la racine du projet, puis
lancer les scripts de `script/stat_des/` et `script/analyse/`. Pour
`build_stats_mod32.R`, il faut aussi `data_raw.zip`.

**Option B — reconstruire toute la base** : télécharger `data_raw.zip`
sur Zenodo et le dézipper à la racine du projet (crée `data/raw/`,
fichiers REI déjà convertis en csv), puis lancer dans l’ordre :

| Ordre | Script                             | Sortie principale                                   |
|-------|------------------------------------|-----------------------------------------------------|
| 1     | `build_communes_redistrictees.R`   | `communes_redistrictees.rds`                        |
| 2     | `build_inventaire_variables_rei.R` | `inventaire_variables_rei.rds`                      |
| 3     | `build_mapping_rei.R`              | `mapping_rei.rds`                                   |
| 4     | `convert_rei_to_parquet.R`         | `REI_{année}.parquet`                               |
| 5     | `build_panel_rei.R`                | `panel_rei.parquet`                                 |
| 6     | `build_covariates.R`               | `cov_geo14.parquet`, `cov_geo20.parquet`            |
| 7     | `build_panel_final.R`              | `panel_final.parquet`                               |
| 8     | `build_panel_analyse.R`            | `panel_analyse.parquet`                             |
| 9     | `build_mvtepci_reel.R`             | `panel_analyse.parquet` (enrichi de `mvtepci_reel`) |

Remarques :

- Les scripts 2 et 3 sont des diagnostics (inventaire des ruptures de
  série REI) : leurs sorties ne sont utilisées par aucun autre script,
  ils peuvent être sautés.
- Les scripts 8 et 9 doivent être lancés dans cet ordre : le script 9
  réécrit `panel_analyse`. Relancer le script 8 seul supprime
  `mvtepci_reel` et empêche les scripts d’analyse de tourner.
- Les scripts 4 et 5 traitent les années dans un `tryCatch` : en cas
  d’erreur sur une année, un message `ERREUR` s’affiche et le script
  continue. Vérifier qu’aucun message de ce type n’apparaît.

## Documentation des scripts

### Construction de la base

Vue d’ensemble des scripts du pipeline, dans leur ordre d’exécution. Le
détail méthodologique complet de chacun est dans les sous-sections
ci-dessous.

#### Mouvements communes

<details>
<summary>
<b>Script 1 — <code>build_communes_redistrictees.R</code></b>
</summary>

**Objectif** : Produit la liste des communes ayant connu un mouvement
entre 2014 et 2025 (créations, rétablissements, fusions, changements de
département), à partir du fichier officiel des mouvements communaux de
l’INSEE. Corse et DOM exclus.

**Entrées** : `v_mvt_commune_2025.csv` (INSEE) <br> **Sortie** :
`communes_redistrictees.rds` 2 848 obs x 5 variables <br> **Packages** :
`data.table`, `here`

**Résultat** : 2 848 communes redistrictées sur 2014-2025.

**Pourquoi ces `mod` ?** Chaque mouvement est identifié par un code
`mod` dans le fichier INSEE. Seuls les mouvements pertinents pour le
redécoupage communal sont gardés :<br> - `20` création, `21`
rétablissement<br> - `30` suppression<br> - `31` fusion simple<br> -
`32` commune nouvelle (équivalent à une fusion simple, mais com conserve
son identité locale (com déléguée) - perd quand même son autonomie
fiscale)<br> - `33` fusion association (commune principale + commune(s)
associée(s))<br> - `34` fusion association devenue fusion simple
(supprime le statut de “commune associée” des anciennes communes,
entraînant la suppression de leur idcom)<br> - `41` changement de
département (donc changement d’idcom)

**Traitement** :<br> **1.** Transformation de `date_eff` (date effective
du mouvement) en date, extraction de l’année (`year`), filtre sur
2014-2025.<br> **2.** Filtre sur les `mod` pertinents listés
ci-dessus.<br> **3.** Pour les créations et rétablissements (`mod`
20/21) : uniformisation sur `com_ap`/`libelle_ap` (code et libellé après
mouvement), stockés sous `com_av`/`libelle_av` pour être cohérent avec
les autres `mod`.<br> **4.** Exclusion Corse (`2A`, `2B`) et DOM (`97`)
via le préfixe départemental de `com_av`.<br> **5.** Une observation par
code INSEE : la première occurrence rencontrée est conservée (le fichier
source étant ordonné chronologiquement, il s’agit du mouvement le plus
ancien).

**Colonnes en sortie** (`communes_redistrictees.rds`) : `code_insee`,
`libelle`, `year`, `date_eff`, `mod`

</details>

#### Données REI

<details>
<summary>
<b>Script 2 — <code>build_inventaire_variables_rei.R</code></b>
</summary>

**Objectif** : Extrait le code et le libellé de chaque variable, pour
chaque année (2014—2025), à partir des fichiers trace REI. Ces
informations servent à identifier et comprendre les ruptures de série du
fichier REI.

**Entrées** : fichiers trace REI (2014—2025), noms et colonnes variables
selon l’année (ex: `REI_2014.xlsx` cols A/B,
`trace_rei_complet_2017.xlsx` cols B/D, `TRACE_REI_2021.xlsx`…) <br>
**Sortie** :`inventaire_variables_rei.rds` 12 022 obs x 3 variables <br>
**Packages** : `readxl`,`data.table`,`stringi`, `here`<br>

**Pourquoi les fichiers trace ?** Ils contiennent suffisamment
d’informations (code, libellé, année) pour faire le mapping nécessaire,
sans avoir à charger les fichiers REI complets (beaucoup plus lourds).

**Traitement** : construction du chemin par année (certains dossiers
extraits en double, géré via `extra_dir`) → import des 2 colonnes utiles
à l’import (position variable selon l’année) via `read_excel` → années
manquantes ignorées (`INTROUVABLE`, script continue) → nettoyage des
codes/libellés (majuscules, espaces homogènes) via `clean_code()` →
sauvegarde en `.rds` pour accélérer les étapes suivantes.

**Colonnes en sortie** (`inventaire_variables_rei.rds`) : `code`,
`libelle`, `annee`

</details>
<details>
<summary>
<b>Script 3 — <code>build_mapping_rei.R</code></b>
</summary>

**Objectif** : Construit la table des non-matchs à partir de
l’inventaire des variables REI, afin d’identifier les ruptures de
séries.

**Entrée** : `inventaire_variables_rei.rds` <br> **Sortie**
:`mapping_rei.rds` <br> **Packages** : `data.table`, `here` <br>

**Résultat** : 1100 MATCH · 452 ONLY_OTHER · 4 ONLY_2023 · 27 variables
avec rupture dans le temps

**Traitement** : *comparaison de présence* entre l’année 2023
(référence, récente et stable) et le reste des années, par variable
(`by = code`) : <br> - Création et classement par statut : `MATCH`,
`ONLY_2023`,`ONLY_OTHER` <br> - Récupération de `first_year`,
`last_year`,`libelle_last`, détection des ruptures temporelles <br> -
Thématisation par mots-clés (`TVA`, `TSE`, `ZFU|ZRU|CFE`, `GEMAPI`,
`CVAE`, `TH`, `AUTRES`) <br> - Conservation des seules lignes non
appariées : `ONLY_2023`, `ONLY_OTHER`<br>

2023 est choisie comme référence car récente et stable, ce qui accélère
le traitement. Cette stratégie peut manquer des changements annulés
entre deux dates intermédiaires, mais comme les non-correspondances REI
sont surtout liées à des réformes fiscales durables, ce risque reste
limité au regard du gain de temps.

**Colonnes en sortie** (`mapping_rei.rds`) : `code`, `libelle_last`,
`statut`, `theme`, `first_year`, `last_year`, `has_break`,
`years_breaks`

Les causes des non-matchs ont fait l’objet d’une investigation manuelle
(notices REI + recherche documentaire). Seuls quelques non-matchs
(renommages) ont nécessité une correction directe dans le panel ;
l’immense majorité s’explique par des réformes fiscales (TH, CVAE,
restructuration REI…) — voir `docs/documentation_nonmatchs_REI.xlsx`
pour le détail complet.

</details>
<details>
<summary>
<b>Script 4 — <code>convert_rei_to_parquet.R</code></b>
</summary>

**Objectif** : Convertit les fichiers REI bruts (CSV, 2014—2025) en
Parquet, un fichier par année, pour limiter la consommation de RAM sur
le reste du pipeline.

**Entrées** : `REI_{année}.csv` (2014—2025)<br> **Sortie** :
`REI_{année}.parquet` <br> **Packages** : `arrow`, `data.table`,
`readxl`, `here`<br>

**Pourquoi Parquet ?** Le projet est mené sur une machine à RAM limitée,
ce qui impose un code efficace en mémoire. Les fichiers REI (CSV) sont
donc convertis en Parquet (package arrow), qui offre : compression
binaire, lecture rapide (stockage en colonnes, accès direct aux colonnes
utiles sans tout scanner contrairement au CSV), interopérabilité (R,
Python, Java) et auto-description (métadonnées intégrées). <br>
Inconvénient : un fichier Parquet ne s’ouvre pas avec Excel/LibreOffice
et n’est pas modifiable manuellement.

**Traitement** : <br> - Import de chaque CSV annuel avec `fread()`.
<br> - Cas particulier 2019-2022 : les en-têtes du CSV ne sont pas
directement exploitables (codes tronqués/dupliqués côté export Excel).
Les vrais codes de variable sont donc récupérés depuis un fichier TRACE
`.xlsx` dédié à ces 4 années, mis en minuscules, puis réinjectés comme
noms de colonnes (`setnames`) — avec un contrôle de cohérence
(`ncol(dt) == length(codes)`) qui signale tout écart au lieu de planter
silencieusement. Pour les 8 autres années, les en-têtes du CSV sont
simplement passés en minuscules (`tolower`). <br> - Export en Parquet
avec `write_parquet()`. <br> - Libération mémoire après chaque année
(`rm(dt); gc(verbose = FALSE)`). <br> - Les années déjà converties sont
sautées (`skip`) au relancement du script, sauf les 4 années à mapping
TRACE (2019-2022) qui sont toujours retraitées. <br>

**Gain observé (REI_2021)** : 111 Mo (CSV) → 23 Mo (Parquet)

**Colonnes en sortie** (`REI_{année}.parquet`) : variables en minuscules
REI brutes de l’année

</details>
<details>
<summary>
<b>Script 5 — <code>build_panel_rei.R</code></b>
</summary>

**Objectif** : Ce script harmonise et nettoie (en utilisant nos 2
analyses précédentes : sur les variables à renommer et les communes à
drop car rupture de séries) les fichiers `REI_{année}.parquet` puis crée
le panel REI.

**Entrées** : `REI_{année}.parquet`, `communes_redistrictees.rds` <br>
**Sorties** : `panel_rei_brut.parquet` (intermédiaire),
`panel_rei.parquet` 419 835 obs x 1 549 variables <br> **Packages** :
`arrow`, `data.table`, `here` <br>

**Résultat** :<br> - `panel_rei` : 36 193 communes uniques<br> -
Communes redistrictées (référentiel) : 2 848 ; retrouvées dans le panel
: 2 675<br> - Communes gardées : 33 518

**Traitement** : <br> **1. Lecture et standardisation, année par année**
: suppression des colonnes dupliquées identiques, `idcom` complété à 5
caractères par des zéros à gauche, toutes les variables converties en
`character` pour éviter les conflits de types entre années <br> **2.
Assemblage** : empilement des années via
`rbindlist(fill = TRUE, use.names = TRUE)` <br> **3. Sauvegarde du
panel** en parquet (`panel_rei_brut.parquet`) <br>

**4. Identification des communes à supprimer** : création de la colonne
`redistrictee` (0/1) à partir du référentiel `communes_redistrictees`
<br> **5. Renommages** issus de l’analyse des non-matchs
(`documentation_nonmatchs_REI.xlsx`) : <br> - Famille **ZT → CV → QV**
(`WC12`, `WE12`, `WR12`, `WD12`) — fusion via `fcoalesce()`,
conservation du nom le plus récent <br> - Famille **CMA** (`CMDFREG`
→`CMAFRDFREG`, `CMDFRGE` → `CMAFRDFRGE`)<br> **6. Filtre Corse, DROM-COM
et St-martin mal codé** : supprime les communes dont le préfixe
départemental (2 premiers caractères de idcom via `substr`) est “2A”,
“2B” ou “97”, ainsi que les deux codes idcom “09777” et “09788”
(Saint-Martin mal renseigné sous le département Ariège dans la source
REI)<br> **7. Sauvegarde du panel** en parquet (`panel_rei.parquet`)

**Colonnes en sortie** : <br> - `panel_rei_brut.parquet` (étape1&2) :
`idcom`, `annee` + toutes les variables REI brutes (en `character`)
<br> - `panel_rei.parquet` (étape3&4&5) : `idcom`, `annee`,
`redistrictee` (0/1) + variables REI (renommages harmonisés inclus)

</details>

#### Données INSEE

<details>
<summary>
<b>Script 6 — <code>build_covariates.R</code></b>
</summary>

**Objectif** : Construit les covariables communales (population,
ménages, revenus/pauvreté, logement, tourisme, chômage) à partir de
plusieurs sources INSEE, harmonisées sur deux géographies de référence :
01/01/2014 et 01/01/2020, pour respecter les millésimes de chaque
source.

**Entrées** : 11 fichiers sources INSEE (population, ménages, Filosofi,
logement, tourisme, chômage), `communes_redistrictees.rds` <br>
**Sorties** : `cov_geo14.parquet`, `cov_geo20.parquet` <br> **Packages**
: `readxl`, `data.table`, `arrow`, `here`

**Fonctions utilitaires** :

| Fonction           | Rôle                                                                             |
|--------------------|----------------------------------------------------------------------------------|
| `read_xls_insee()` | Lecture standardisée des fichiers Excel INSEE (en-têtes ligne 6, `skip = 5`)     |
| `pad_idcom()`      | Code commune trimé, complété à 5 caractères par des zéros à gauche               |
| `pct(num, den)`    | Pourcentage avec gestion des cas limites (`NA` si dénominateur `NA`, `0` si nul) |
| `fix_dec()`        | Conversion décimale virgule → point (fichiers INSEE 2020)                        |
| `is_corse_dom()`   | Identifie Corse (`2A`/`2B`) et DOM (`971`—`976`) pour les supprimer              |

**Traitement** : <br> 1. **Lecture et standardisation** de `idcom`
(`pad_idcom()`) pour chaque source, par millésime<br> 2. **Variables
dérivées** — pourcentages (`pct()`) pour population/ménages/logement,
conversion décimale (`fix_dec()`) pour Filosofi 2020<br> 3. **Chômage**
— moyenne trimestrielle par département (détail ci-dessous), distribuée
à chaque commune via le préfixe de `idcom`<br> 4. **Fusion des tables**
par `idcom` (`Reduce(merge, ...)`, jointure complète) — une pour la
géographie 2014, une pour la géographie 2020 (détail ci-dessous)<br> 5.
**Ajout de `redistrictee`** (0/1) à partir de `communes_redistrictees`
<br> 6. **Filtre géographique** Corse/DOM (`is_corse_dom()`), harmonisé
avec `panel_rei`<br> 7. **Sauvegarde** des deux tables en parquet<br>

**Résultat** :<br> - `cov_geo14` : 36 237 communes × 39 variables<br> -
`cov_geo20` : 34 524 communes × 39 variables<br>

**Colonnes en sortie** :

| Thème              | Suffixe     | Variables                                                                                                         |
|--------------------|-------------|-------------------------------------------------------------------------------------------------------------------|
| Population & âge   | `_12`/`_17` | `pop_tot`, `pop_0014`, `pop_1529`, `pop_3044`, `pop_4559`, `pop_6074`, `pop_7589`, `pop_90p` + `pct_` par tranche |
| Ménages & familles | `_12`/`_17` | `nb_men`, `men_seul`, `men_coupsenf`, `men_coupaenf`, `men_mono` + `pct_` par catégorie                           |
| Filosofi           | `_13`/`_20` | `med_nv`                                                                                                          |
| Logement           | `_12`/`_17` | `nb_log`, `nb_rp`, `nb_rs`, `nb_vac`, `pct_rp`, `pct_rs`, `pct_vac`                                               |
| Tourisme           | `_15`/`_20` | `nb_hotel`, `nb_ch_hotel`, `nb_camping`, `nb_emp_camp`                                                            |
| Chômage            | `_12`/`_17` | `txcho`                                                                                                           |
| —                  | —           | `redistrictee` (0/1)                                                                                              |

</details>

#### Panel final

<details>
<summary>
<b>Script 7 — <code>build_panel_final.R</code></b>
</summary>

**Objectif** : Fusionne le panel fiscal (`panel_rei`) et les covariables
communales (`cov_geo14`), résout les écarts de périmètre entre les deux
tables, exclut les grandes villes et les communes mortes, puis construit
les variables d’intérêt (taux de TH et de TF harmonisés) pour obtenir le
panel final utilisé dans l’analyse.<br>

**Entrées** : `panel_rei.parquet` (419 835 obs × 1 549 variables),
`cov_geo14.parquet` (36 237 communes × 39 variables)<br> **Sorties** :
`panel_final.parquet`<br> **Packages** : `here`, `arrow`,
`data.table`<br>

**Fonctions utilitaires** :<br> - `is_plm_arrdt()` : Identifie les codes
d’arrondissement de Paris/Lyon/Marseille (`751xx`, `693xx`, `132xx`)
publiés par l’INSEE/Filosofi en plus du code de la ville globale<br>

**Traitement** :<br> 1. **Diagnostic des écarts de périmètre** —
comparaison des `idcom` entre `panel_rei` et `cov_geo14`
(`setdiff()`)<br> 2. **Résolution des écarts** (3 cas structurels,
détail ci-dessous)<br> 3. **Fusion** — jointure interne `panel_rei` ×
`cov_geo14` par `idcom`, contrôles qualité (obs/commune, doublons
`idcom`×`annee`, format `idcom`)<br> 4. **Filtres additionnels** —
exclusion des grandes villes (`pop_tot_12 ≥ 100 000`, 39 communes) et
des 6 communes mortes de la Meuse (secteur Verdun, 0 habitant depuis
1918)<br> 5. **Création des variables d’intérêt** — taux de TH et de TF
harmonisés (détail ci-dessous)<br> 6. **Sauvegarde** du panel final en
parquet<br>

<details>
<summary>
Détail étape 2 — résolution des écarts de périmètre
</summary>

| Cas                 | Table       | Action                    | Raison                                                                  |
|---------------------|-------------|---------------------------|-------------------------------------------------------------------------|
| Arrondissements PLM | `cov_geo14` | Exclus (`is_plm_arrdt()`) | Filosofi publie par arrondissement, la fiscalité REI par ville globale  |
| 55138, 76601        | `panel_rei` | Exclues                   | Communes rétablies, absentes des covariables millésime 2012/2013        |
| 09304 (Suzan)       | `cov_geo14` | Exclue                    | Fiscalité rattachée à La Bastide-de-Sérou (09042), sans cadastre propre |

</details>
<details>
<summary>
Détail étape 5 — création des variables d’intérêt
</summary>

**Taxe d’habitation (TH)**

- `th_com_vote = fcoalesce(h12vote, h12)` — bascule taux voté
  (disponible à partir de 2019, post-réforme) / taux net (avant 2019)
- `th_epci_vote = fcoalesce(h32vote, h32)`
- `bloc_vote = th_com_vote + th_epci_vote`
- Ruptures de série à connaître : 2018 (début dégrèvement progressif
  RP), 2020–2022 (gel légal des taux, LFI), 2023 (suppression totale TH
  sur les résidences principales)

**Taxe foncière sur le bâti (TF)**

- `tf_com_vote = fcoalesce(e12vote, e12)` — **brut**, pollué à partir de
  2021 par le transfert de la part départementale aux communes (LFI
  2020, art. 16)
- `tf_com_vote_net` — neutralisé du transfert via `e42` (taux
  départemental officiel, disponible dans le REI jusqu’en 2020) :
  `tf_com_vote - e42_2020` à partir de 2021, `tf_com_vote` sinon.
  Validation croisée : approximation par effets fixes départementaux,
  écart moyen de 0.001 point avec `e42`
- `tf_epci_vote = fcoalesce(e32vote, e32)` — non affecté par le
  transfert
- `bloc_vote_tf_brut = tf_com_vote + tf_epci_vote` (conservé uniquement
  pour documenter le saut de 2021)
- `bloc_vote_tf = tf_com_vote_net + tf_epci_vote` — **variable utilisée
  dans toutes les analyses de dynamique**
- `e42_2020` : valeur de `e42` en 2020, reportée par commune (variable
  technique intermédiaire)

</details>

**Résultat** :<br> - `panel_final` : 419 276 obs × 1 597 variables<br> -
36 146 communes uniques<br> - `redistrictee` : 33 474 (= 0), 2 672 (=
1), 0 `NA`<br>

**Colonnes en sortie** :<br> - `panel_rei` : fiscalité REI harmonisée +
`redistrictee`<br> - `cov_geo14` : covariables communales (cf. Script
6)<br> - Ajoutées ici : `th_com_vote`, `th_epci_vote`, `bloc_vote`,
`tf_com_vote`, `tf_com_vote_net`, `tf_epci_vote`, `bloc_vote_tf_brut`,
`bloc_vote_tf`, `e42_2020`<br>

</details>

#### Panel d’analyse

<details>
<summary>
<b>Script 8 — <code>build_panel_analyse.R</code></b>
</summary>

**Objectif** : version allégée de `panel_final`, restreinte aux communes
sans mouvement communal (`redistrictee == 0`), aux années 2014-2024 et
aux colonnes utiles à l’analyse.

**Entrée** : `panel_final.parquet` <br> **Sortie** :
`panel_analyse.parquet` <br> **Packages** : `here`, `data.table`,
`arrow`

**Colonnes conservées** : identifiants (`idcom`, `annee`,
`redistrictee`), taux de TH et de TFPB (bruts, votés, harmonisés,
`e42`), covariables de population, ménages et logement (millésime 2012),
revenu médian (2013), tourisme (2015), chômage (2012).

**Résultat** : 33 474 communes uniques.

</details>
<details>
<summary>
<b>Script 9 — <code>build_mvtepci_reel.R</code></b>
</summary>

**Objectif** : construire le contrôle du bruit institutionnel lié aux
recompositions intercommunales. Le script établit une typologie des
mouvements de périmètre EPCI, en distinguant les communes qui changent
elles-mêmes d’EPCI (*actrices*) de celles dont l’EPCI change de
composition autour d’elles (*spectatrices*). Il en déduit `mvtepci_reel`
et `annees_depuis_mvt_reel`, qu’il ajoute à `panel_analyse`.

**Entrées** : `panel_analyse.parquet`, `EIMC_CHANGE_2000_2024.csv`
(Agrawal, Breuillé, Lafond et Tricaud) <br> **Sorties** :
`panel_analyse.parquet` (réécrit),
`output/diag_mvt_epci/analyses_mvtepci.xlsx` <br> **Packages** : `here`,
`data.table`, `arrow`, `openxlsx`

**Typologie** (`type_mvt`, par transition annuelle, à partir de
`siren_eimc`, `same_lists`, `pure_merger`, `nbmun_eimc_banatic`) :

| Type                                                               | Définition                                                         | Statut                    |
|--------------------------------------------------------------------|--------------------------------------------------------------------|---------------------------|
| `fusion_pure`                                                      | la commune change de SIREN EPCI, par fusion pure d’EPCI            | retenue                   |
| `transfert_direct`                                                 | la commune change de SIREN EPCI, hors fusion pure                  | retenue                   |
| `isolee_rejoint_epci` / `devient_isolee`                           | la commune rejoint / quitte un EPCI                                | écartée (effectif faible) |
| `epci_grossit` / `epci_retrecit` / `epci_change_compo_indetermine` | la commune garde son EPCI, qui gagne / perd / échange des communes | spectatrice               |
| `stable`                                                           | aucun changement                                                   | référence                 |

**Variables ajoutées** :

- `type_mvt`
- `mvtepci_reel` : 1 si `fusion_pure` ou `transfert_direct`, 0 sinon
- `annees_depuis_mvt_reel` : nombre d’années depuis le dernier mouvement
  réel (0 l’année du mouvement, −1 si aucun mouvement)

**Diagnostics** (enregistrés dans l’Excel) : taux de mouvement par
année, répartition des types, équilibre de `mvtepci_reel` entre les
groupes de Berland (2017), variation des taux TH par type, part des
communes qui ajustent leur taux, profil des communes selon
`mvtepci_reel` et l’ajustement.

**Remarques** :

- `panel_analyse` est restreint à **2014-2022** par ce script : c’est la
  période de l’extension TFPB (`did_tf.R`).
- 5 communes de Haute-Marne (52033, 52124, 52266, 52278, 52465) sont
  absentes de la source EIMC : `mvtepci_reel = 0` par défaut.

</details>

### Statistiques descriptives

Les scripts se trouvent dans `script/stat_des/`. Ils lisent
`panel_final` ou `panel_analyse` (scripts 8 et 9) et écrivent leurs
figures dans `output/<nom_du_script>/`. Ils sont indépendants les uns
des autres.

<details>
<summary>
<b>Fonctions — <code>fonctions_graphs.R</code></b>
</summary>

**Ne se lance pas seul** : appelé avec `source()` par `build_stats_th.R`
et `build_stats_tf.R`.

| Section                 | Contenu                                                                                                                                                                      |
|-------------------------|------------------------------------------------------------------------------------------------------------------------------------------------------------------------------|
| Style                   | `theme_figures`, `minuscule_debut()`                                                                                                                                         |
| Ruptures réglementaires | TH : `ruptures`, `guide_ruptures`, `gel_taux` (gel légal 2020-2022) · TFPB : `ruptures_tf`, `guide_ruptures_tf` (transfert 2021)                                             |
| Classes de taille       | `classify_taille_standard()` (6 classes à bornes rondes), `classify_taille_fine()` (6 classes calées sur les quantiles, utilisée par défaut) + couleurs et ordres de légende |
| Agrégation              | `agg_taille()` : moyenne d’une variable par année × taille, avec une ligne « Ensemble »                                                                                      |
| Figures d’évolution     | `build_figures_taux()` (TH) et `build_figures_taux_tf()` (TFPB) : 4 figures (bloc, commune, EPCI, variation annuelle)                                                        |
| Décomposition           | `build_decomposition_bloc()` : contributions commune / EPCI à la variation du taux du bloc, par taille, avec filtre optionnel sur `mvtepci_reel`                             |
| Mécanisme EPCI          | `analyse_mecanisme_mvtepci()`, `fig_convergence_mvtepci()` : variation du taux EPCI selon le type de mouvement et le taux initial                                            |
| Contrefactuel           | `build_contrefactuel()` : tendance pré-choc extrapolée vs taux observé                                                                                                       |

**Packages** : `here`, `data.table`, `arrow`, `ggplot2`, `ggnewscale`

</details>
<details>
<summary>
<b>Taux de TH — <code>build_stats_th.R</code></b>
</summary>

**Objectif** : évolution des taux de TH (bloc communal, commune, EPCI)
selon la taille des communes, décomposition des variations entre commune
et EPCI, effet miroir de 2017 et rattrapage après le gel des taux.

**Entrées** : `panel_analyse.parquet`, `fonctions_graphs.R` <br>
**Sorties** (`output/stats_th/`) :

| Fichier                                  | Contenu                                                                |
|------------------------------------------|------------------------------------------------------------------------|
| `fig1_…` à `fig4_…_th.png`               | taux du bloc / commune / EPCI / variation annuelle, découpage standard |
| `fig12_…` à `fig42_…_th.png`             | mêmes figures, découpage fin                                           |
| `fig5_decomposition_niveau.png`          | contributions commune / EPCI par taille, toutes communes               |
| `fig6_decomposition_niveau_mvtepci0.png` | idem, communes sans mouvement EPCI                                     |
| `fig6d_decomposition_ensemble.png`       | idem, ensemble des communes (2015-2022)                                |
| `fig7_part_epci_mvtepci0.png`            | part de l’EPCI dans le taux du bloc                                    |
| `fig10_contrefactuel_rattrapage.png`     | taux observé vs tendance pré-gel                                       |

**Résultats affichés** : variation des taux commune / EPCI en 2017 selon
`mvtepci_reel`, dispersion des taux par année, écarts au contrefactuel.
<br> **Packages** : `here`, `data.table`, `arrow`, `ggplot2`,
`ggnewscale`

**Dans le mémoire** : Figure 4 (`fig6d_decomposition_ensemble.png`),
§2.4.1

</details>
<details>
<summary>
<b>Taux de TFPB — <code>build_stats_tf.R</code></b>
</summary>

**Objectif** : même analyse que pour la TH, appliquée à la TFPB, sur le
taux neutralisé du transfert départemental de 2021 (`tf_com_vote_net`,
`bloc_vote_tf`).

**Entrées** : `panel_analyse.parquet`, `fonctions_graphs.R`,
`EIMC_CHANGE_2000_2024.csv` <br> **Sorties** (`output/stats_tf/`) :

| Fichier                                     | Contenu                                                           |
|---------------------------------------------|-------------------------------------------------------------------|
| `fig4bis_tf_brut_vs_net.png`                | taux du bloc avant / après neutralisation du transfert            |
| `fig1_…` à `fig4_…_tf.png`                  | taux du bloc / commune / EPCI / variation annuelle, découpage fin |
| `fig5_tf_decomposition_niveau.png`          | contributions commune / EPCI par taille                           |
| `fig6_tf_decomposition_niveau_mvtepci0.png` | idem, communes sans mouvement EPCI                                |
| `fig7_tf_part_epci_mvtepci0.png`            | part de l’EPCI dans le taux du bloc                               |
| `fig9_tf_convergence_mvtepci1.png`          | taux EPCI initial vs variation 2017 (communes en mouvement)       |
| `fig10_tf_residu_post_neutralisation.png`   | rupture résiduelle en 2021 après neutralisation                   |

**Résultats affichés** : variation des taux en 2017 selon
`mvtepci_reel`, variation EPCI par type de mouvement, dispersion. <br>
**Packages** : `here`, `data.table`, `arrow`, `ggplot2`, `ggnewscale`

**Dans le mémoire** : aucune figure reprise directement (analyses
exploratoires)

</details>
<details>
<summary>
<b>Covariables et taux en 2014 —
<code>build_stats_base_2014.R</code></b>
</summary>

**Objectif** : examen des covariables en coupe 2014 : distributions,
liens avec les taux de TH et de TFPB (commune et EPCI), corrélations
entre covariables.

**Entrée** : `panel_final.parquet` <br> **Sorties**
(`output/stats_base_2014/`) :

- distributions : `fig_distribution_th_tfpb.png`,
  `fig_distribution_covariates.png`, `distrib_pop.png`,
  `distrib_th_2014.png`, `distrib_tfb_2014.png`,
  `distrib_th_epci_2014.png`, `distrib_tfb_epci_2014.png`
- nuages de points : `fig_scatter_<covariable>.png` (une image par
  covariable), `fig_scatter_toutes_covariates.png`,
  `fig_comparaison_tourisme.png`, `fig_scatter_log_pop_tot_12.png`,
  `scatter_th_tfb.png`
- corrélations : `table_comparaison_correlations.csv` (Spearman,
  covariable × taux), `fig_matrice_correlation.png`

**Packages** : `here`, `data.table`, `arrow`, `ggplot2`, `scales`,
`corrplot`, `gridExtra`

**Dans le mémoire** : aucune figure reprise directement (analyses
exploratoires)

</details>
<details>
<summary>
<b>Communes nouvelles — <code>build_stats_mod32.R</code> (script
annexe)</b>
</summary>

> Script annexe. La carte par département (`dep_fus.png`) nécessite des
> objets (`deps_choro`, `deps_label`) qui ne sont pas créés dans le
> script : elle n’est pas reproductible en l’état.

**Objectif** : caractériser les communes exclues du panel parce qu’elles
ont fusionné. Seules les communes nouvelles (`mod` 32) sont retenues,
soit 98,6 % des mouvements.

**Entrées** : `cov_geo14.parquet`, `communes_redistrictees.rds`,
`v_mvt_commune_2025.csv` ; **téléchargés à l’exécution** : coordonnées
des communes (opendatasoft) et contours des départements
(france-geojson) <br> **Sorties** (`output/stats_mod32/`) :

| Fichier                                           | Contenu                                                       |
|---------------------------------------------------|---------------------------------------------------------------|
| `tableau_moyennes.html`, `tableau_medianes.html`  | tableaux d’équilibre stables vs fusionnées                    |
| `distrib_pop_fus_stables.png`                     | répartition par tranche de population                         |
| `scatter_rs_redistr.png`                          | résidences secondaires vs part de fusionnées, par département |
| `com_fus.png`, `dep_fus.png`, `com_fus_annee.png` | cartes des communes fusionnées                                |
| `distrib_absorbees.png`                           | nombre de communes absorbées par commune absorbante           |
| `distrib_fus_annee_bar.png`                       | nombre de fusions par année                                   |

Les commentaires des graphiques sont dans
`docs/commentaires_graphiques_mod32.pdf`.

**Packages** : `here`, `arrow`, `data.table`, `ggplot2`, `sf`, `knitr`,
`kableExtra`, `patchwork`, `rnaturalearth`, `rnaturalearthdata`,
`dplyr`, `ggrepel`

**Dans le mémoire** : Figures 2 (`dep_fus.png`) et 3
(`com_fus_annee.png`), §2.3

</details>
<details>
<summary>
<b>Poids des taxes — <code>build_stats_poids_taxes.R</code></b>
</summary>

**Objectif** : (A) poids relatif de la TH, de la TFPB et de la CFE dans
les recettes, par taille de commune et dans le temps ; (B) reproduction
du Graphique 1 de la note IPP (Taugourdeau & Berland, 2022) :
répartition des taxes locales entre communes et EPCI en 2017.

**Entrée** : `panel_final.parquet` <br> **Sortie** :
`output/stats_poids_taxes/fig_poids_th_tfpb_cfe.png` ; la partie B
affiche ses résultats dans la console

**Variables REI utilisées** : produits `h13`/`h33` (TH), `e13`/`e33`
(TFPB), `b13`/`b33` (TFNB), `p13` + `p33_1`/`p33_2`/`p33_3` (CFE),
`cvaecom`/`cvaegfp` (CVAE), `f23` à `f83` ventilés par `teombenef`
(TEOM) <br> **Packages** : `here`, `data.table`, `arrow`, `ggplot2`

**Dans le mémoire** : la Figure 1 est reprise de la note IPP ; la partie
B en reproduit les chiffres (§1.1)

</details>

### Analyse et régressions

Les scripts se trouvent dans `script/analyse/`. Ils lisent
`panel_analyse.parquet` (scripts 8 et 9) et reconstruisent eux-mêmes les
groupes de Berland (2022) : **traité** `D = 1` si `pct_rs_12 < 1`,
**contrôle** `D = 0` si `pct_rs_12 > 40`, réforme en 2017 (`Tt`,
`Dit = D × Tt`). Les tableaux de régression s’affichent dans la console,
et les figures sont enregistrées dans `output/did/`.

<details>
<summary>
<b>Réplication de Berland (2022) — <code>did_brice.R</code></b>
</summary>

**Objectif** : répliquer le DiD de Berland (2022) sur la TH et la TFPB
(2014-2020), puis mesurer la part du coefficient qui s’explique par le
bruit institutionnel lié aux mouvements d’EPCI, en contrôlant pour
`mvtepci_reel`.

**Entrée** : `panel_analyse.parquet` <br> **Packages** : `here`,
`data.table`, `arrow`, `fixest`, `car`, `stargazer`, `ggplot2`, `broom`,
`stringr`

**Étapes** :

| Section             | Contenu                                                                                                                                           | Sortie                                |
|---------------------|---------------------------------------------------------------------------------------------------------------------------------------------------|---------------------------------------|
| 1\. Échantillon     | groupes traité / contrôle, 2014-2020                                                                                                              | console (effectifs)                   |
| 2a. Équilibre       | Table 1 : moyenne, écart-type, min, max des covariables par groupe (2017)                                                                         | console                               |
| 2b. Tendances       | taux moyens H12, H32, E12, E32 par groupe                                                                                                         | `fig_tendances_{h12,h32,e12,e32}.png` |
| 3a-b. OLS           | `ols`, `ols_ctrl` (avec `pop_tot_12`, `txcho_12`)                                                                                                 | console                               |
| 3c. TWFE            | effets fixes commune + année, erreurs-types clusterisées par commune                                                                              | console                               |
| 3d-e. Contrôle EPCI | `twfe_ctrl` : ajout de `i(annees_depuis_mvt_reel, ref = -1)`, comparaison avec le simple indicateur `mvtepci_reel`, % de réduction du coefficient | console                               |
| 4\. Event study     | référence 2016, avec et sans contrôle ; tests de Wald (égalité 2017-2020)                                                                         | `fig_event_{h12,h32}.png`             |
| 5a. Placebo         | réforme fictive en 2015 et 2016                                                                                                                   | console                               |
| 5b. Seuils          | seuil du groupe contrôle de 5 à 50 % de résidences secondaires                                                                                    | console                               |

**Dans le mémoire** : §3.1 à §3.5 ; Tableaux 7 à 21 ; Figures 5 à 7

</details>
<details>
<summary>
<b>Extension TFPB 2014-2022 — <code>did_tf.R</code></b>
</summary>

**Objectif** : étendre le DiD à la TFPB sur 2014-2022. La TH est exclue
de cette extension, car le gel des taux (2020-2022) puis la restriction
aux résidences secondaires (2023) ne laissent plus de variation
exploitable. On utilise le taux communal neutralisé du transfert
départemental de 2021 (`tf_com_vote_net`).

**Entrée** : `panel_analyse.parquet` <br> **Sortie** : console
uniquement <br> **Packages** : `here`, `data.table`, `arrow`, `fixest`,
`stargazer`

**Spécifications** : OLS, TWFE, TWFE avec contrôle
`annees_depuis_mvt_reel`, event study (référence 2016), avec et sans
contrôle, pour E12 (net) et E32.

**Dans le mémoire** : §3.6 ; Tableaux 22 et 23

</details>

## Correspondance avec le mémoire

| Élément du mémoire                | Script                                                                                                       | Sortie                                                      |
|-----------------------------------|--------------------------------------------------------------------------------------------------------------|-------------------------------------------------------------|
| Figure 1                          | reprise de la note IPP (Taugourdeau & Berland, 2022) ; reproduite par `build_stats_poids_taxes.R` (partie B) | console                                                     |
| Figures 2 et 3, §2.3              | `build_stats_mod32.R`                                                                                        | `output/stats_mod32/dep_fus.png`, `com_fus_annee.png`       |
| Tableau 3                         | `build_mapping_rei.R` + analyse manuelle                                                                     | `docs/documentation_nonmatchs_REI.xlsx`                     |
| Figure 4                          | `build_stats_th.R`                                                                                           | `output/stats_th/fig6d_decomposition_ensemble.png`          |
| Tableaux 5 et 6, §2.4.3 et §2.4.4 | `build_mvtepci_reel.R`                                                                                       | `output/diag_mvt_epci/analyses_mvtepci.xlsx`                |
| Figures 5 et 6                    | `did_brice.R` (2b)                                                                                           | `output/did/fig_tendances_h12.png`, `fig_tendances_e12.png` |
| Tableaux 7 et 8                   | `did_brice.R` (2a)                                                                                           | console                                                     |
| Tableau 9                         | `did_brice.R` (3d-e)                                                                                         | console                                                     |
| Tableaux 10 et 11                 | `did_brice.R` (3a-b)                                                                                         | console (`stargazer`)                                       |
| Tableau 12                        | `did_brice.R` (3c)                                                                                           | console                                                     |
| Tableau 13                        | `did_brice.R` (3d)                                                                                           | console                                                     |
| Tableaux 14 à 16, Figure 7        | `did_brice.R` (4)                                                                                            | console, `output/did/fig_event_h12.png`                     |
| Tableaux 17 à 20                  | `did_brice.R` (5a)                                                                                           | console                                                     |
| Tableau 21                        | `did_brice.R` (5b, `table_par_seuil()`)                                                                      | console                                                     |
| Tableaux 22 et 23                 | `did_tf.R`                                                                                                   | console                                                     |
| Annexe 6 (équivalence OLS/TWFE)   | `script/analyse/` (à ajouter)                                                                                | console                                                     |

Les tableaux de régression produits par `etable()` (`fixest`) utilisent
les seuils de significativité de `fixest` : \*\*\* p\<0,001 ; \*\*
p\<0,01 ; \* p\<0,05 ; . p\<0,1.

## Citation et licence

Penasse, C. (2026). *Réforme de la taxe d’habitation : réplication d’un
effet de transfert fiscal, corrigé du bruit institutionnel lié aux
recompositions intercommunales*. Mémoire de stage, M2 Applied Economics,
Toulouse School of Economics / CREST. Données : \[DOI Zenodo\].

Code sous licence MIT. Données dérivées sous licence CC BY 4.0 ; les
données sources restent soumises à la licence de leurs producteurs
(Licence Ouverte Etalab pour la DGFiP et l’INSEE).
