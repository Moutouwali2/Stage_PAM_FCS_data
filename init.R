# ======================================================================
#  init.R — Préparation des données pour le Dashboard FCS (WFP/PAM)
#  Objectifs :
#   1) Charger les packages
#   2) Définir paramètres WFP (poids, seuils, mapping sources)
#   3) Lire le 1er CSV du dossier data/
#   4) Nettoyer/standardiser les données
#   5) Calculer FCS + catégories
#   6) Produire les jeux dérivés pour les graphiques Highcharter
# ======================================================================


# =========================== 1) PACKAGES ===============================
# -- Packages --
libs <- c("shiny","tidyverse","highcharter","bslib")   # liste des packages requis
invisible(lapply(libs, require, character.only = TRUE))
# ^ lapply() charge chaque package par son nom (character.only=TRUE)
#   invisible() évite d'imprimer le retour en console.


# ====================== 2) PARAMÈTRES WFP (CONSTANTES) ================
# -- Paramètres WFP --
# Poids (coefficients) officiels pour le calcul du FCS par groupe alimentaire :
#  - FCSStap : Céréales/Racines (2)
#  - FCSPulse : Légumineuses (3)
#  - FCSDairy : Produits laitiers (4)
#  - FCSPr    : Viandes/Poissons/Oeufs (4)
#  - FCSVeg   : Légumes (1)
#  - FCSFruit : Fruits (1)
#  - FCSFat   : Huiles (0.5)
#  - FCSSugar : Sucres (0.5)
#  - FCSCond  : Condiments (0)
weights <- c(FCSStap=2, FCSPulse=3, FCSDairy=4, FCSPr=4, FCSVeg=1, FCSFruit=1,
             FCSFat=0.5, FCSSugar=0.5, FCSCond=0)

# Seuils de classification du score FCS :
#  - Poor       : <= 21
#  - Borderline : >21 et <= 35
#  - Acceptable : > 35
thresholds <- c(poor=21, borderline=35)

# Dictionnaire (mapping) code source -> libellé lisible
# (ex : "500" = "Acheté", "1000" = "Aide alimentaire")
sr_map <- c(`100`="Production propre",`200`="Chasse/pêche",`300`="Cueillette",
            `400`="Prêt/Emprunt",`500`="Acheté",`600`="Crédit",`700`="Mendier",
            `800`="Échange",`900`="Cadeaux famille/amis",`999`="Autre",`1000`="Aide alimentaire")


# ====================== 3) DÉFINIR LES COLONNES FRÉQUENCE =============
# -- Colonnes attendues --
freq_cols <- names(weights)
# ^ Les colonnes de fréquence dans le CSV doivent correspondre à ces noms
#   (une colonne par groupe : FCSStap, FCSPulse, … FCSCond)


# ===================== 4) PETITES FONCTIONS UTILITAIRES ===============
# -- Utilitaires --

clip07 <- function(x) pmax(pmin(x,7),0)
# ^ Borne les valeurs entre 0 et 7 (jours consommés par semaine)

to_num  <- function(x) suppressWarnings(as.numeric(x))
# ^ Conversion "souple" en numérique (retourne NA si non-nombre)

std_na  <- function(z){
  # ^ Standardise les valeurs manquantes : "", "na", "n/a", "nan" -> NA
  z <- trimws(tolower(as.character(z)))     # trim + minuscule + cast character
  z[z %in% c("","na","n/a","nan")] <- NA
  z
}

norm_txt <- function(x) enc2utf8(as.character(x))
# ^ Normalise en UTF-8 (utile sous Windows / pour éviter des encodages bizarres)


# ===================== 5) LIRE LE 1er CSV DANS data/ ==================
# -- Lire le CSV (1er .csv dans data/) --
csv_path <- list.files("data", "\\.csv$", full.names = TRUE)[1]
# ^ Liste les fichiers .csv ; prends le 1er (index [1])

stopifnot(!is.na(csv_path))
# ^ Stoppe avec erreur si on n'a pas trouvé de CSV

df <- readr::read_csv(csv_path, show_col_types = FALSE)
# ^ Charge le CSV dans df (tibble). show_col_types=FALSE pour éviter le spam en console.


# ======= 6) TROUVER LES COLONNES "SOURCE" AUTOMATIQUEMENT =============
# -- Détecter automatiquement les colonnes "source" (SRf/SR/Source) --
# Les fichiers sources utilisent des suffixes différents : _SRf, _SR, _Source, _source.
possible_suffixes <- c("_SRf","_SR","_Source","_source")

# Crée une map groupe -> nom de la colonne source (au départ NA)
src_cols_map <- setNames(rep(NA_character_, length(freq_cols)), freq_cols)

for (suf in possible_suffixes) {
  cand <- paste0(freq_cols, suf)          # ex: "FCSStap_SRf", "FCSPulse_SRf", ...
  present <- cand[cand %in% names(df)]    # garde seulement ceux qui existent vraiment dans df
  if (length(present)) {
    grp <- sub(paste0(suf,"$"), "", present) # enlève le suffixe -> on retrouve le nom du groupe d'origine
    src_cols_map[grp] <- present             # associe groupe -> nom de la colonne source
  }
}

# Si des colonnes source manquent encore, on arrête avec un message clair
if (anyNA(src_cols_map)) {
  stop("Colonnes source manquantes pour : ",
       paste(names(src_cols_map)[is.na(src_cols_map)], collapse=", "),
       "\nColonnes disponibles : ", paste(names(df), collapse=", "))
}

# src_cols : vecteur final des colonnes source, dans le même ordre que freq_cols
src_cols <- unname(src_cols_map[freq_cols])


# ============== 7) NETTOYAGE MINIMAL (ALIGNÉ AUX RÈGLES WFP) ==========
# -- Nettoyage minimal (aligné WFP) --
df <- df |>
  # (a) pour chaque colonne de fréquence : extraire un nombre (si "3 j", "4jours", etc.),
  #     convertir en numérique puis borner à 0..7
  mutate(across(all_of(freq_cols),
                ~ clip07(to_num(stringr::str_extract(as.character(.x), "-?\\d+"))))) |>
  # (b) pour chaque colonne source : standardiser NA (vides, "na", ...)
  mutate(across(all_of(src_cols), std_na)) |>
  # (c) garder uniquement les codes sources connus (sinon NA)
  mutate(across(all_of(src_cols), ~ ifelse(.x %in% names(sr_map), .x, NA))) |>
  # (d) remplacer les codes par les libellés (facteur) définis dans sr_map
  mutate(across(all_of(src_cols), ~ factor(sr_map[.x], levels=unique(sr_map))))


# ======================== 8) CALCUL DU SCORE FCS =======================
# -- FCS (NA => score NA, pas d'imputation) --

# Matrice des fréquences : n_lignes (ménages) × n_groupes (9)
freq_mat <- as.matrix(df[freq_cols])

# Produit matriciel : (chaque ligne) %*% (poids) -> score FCS
# Remarque : si une cellule est NA, le produit donne NA pour la ligne (pas d'imputation)
df$FCS_score <- as.numeric(freq_mat %*% weights[freq_cols])   # produit matriciel (NA -> NA)

# Catégorisation du FCS selon les seuils
df$FCS_cat <- dplyr::case_when(
  is.na(df$FCS_score) ~ "Non calculable",                     # score manquant -> catégorie spécifique
  df$FCS_score <= thresholds["poor"] ~ "Poor",                # <= 21
  df$FCS_score <= thresholds["borderline"] ~ "Borderline",    # 21 < score <= 35
  TRUE ~ "Acceptable"                                         # > 35
)


# ========== 9) JEUX DÉRIVÉS (ALIMENTER LES GRAPHIQUES SHINY) ==========

# --------------------- (1) Heatmap 0..7 jours --------------------------
# Objectif : pour chaque (groupe, nb_jours 0..7), % de ménages concernés
dist_days <- tidyr::expand_grid(group=freq_cols, day=0:7) |>        # grille complète (toutes combinaisons)
  dplyr::left_join(
    df |>
      tidyr::pivot_longer(all_of(freq_cols), names_to="group", values_to="days") |>  # format long : une ligne = (ménage, groupe)
      dplyr::filter(!is.na(days)) |>                                                 # garder les valeurs connues
      dplyr::count(group, days) |>                                                   # compteur par (groupe, jours)
      dplyr::group_by(group) |>
      dplyr::mutate(pct = 100*n/sum(n)) |>                                           # pourcentage dans le groupe
      dplyr::ungroup() |>
      dplyr::rename(day=days),                                                       # renommer pour le join
    by=c("group","day")
  ) |>
  dplyr::mutate(pct = tidyr::replace_na(pct, 0))                                     # si aucune occurrence : 0 %


# --------------------- (2) Intensité 0 / 1–2 / 3–4 / 5–7 --------------
# Binning des jours consommés en 4 classes
bin_days <- function(x) cut(x, breaks=c(-Inf,0,2,4,7), labels=c("0","1-2","3-4","5-7"))

intensity <- df |>
  tidyr::pivot_longer(all_of(freq_cols), names_to="group", values_to="days") |>     # format long
  dplyr::mutate(bin = bin_days(days)) |>                                            # découpe en classes
  dplyr::filter(!is.na(bin)) |>                                                     # enlève les NA
  dplyr::count(group, bin) |>                                                       # compte par (groupe, classe)
  dplyr::group_by(group) |>
  dplyr::mutate(pct = 100*n/sum(n)) |>                                              # pourcentage par groupe
  dplyr::ungroup()


# --------------------- (3) Diversité (nb groupes ≥ 1j) ----------------
# Pour chaque ménage : nombre de groupes alimentaires consommés au moins 1 jour
diversity <- df |>
  dplyr::transmute(divers = rowSums(across(all_of(freq_cols), ~ as.integer(!is.na(.x) & .x>=1))))


# --------------------- (4) Part des sources (empilé) ------------------
# Pour chaque groupe consommé (>0 j), part de chaque source (achat, don, etc.)
sr_share <- purrr::map2_dfr(freq_cols, src_cols, \(f,s) tibble(group=f, days=df[[f]], src=df[[s]])) |>
  dplyr::filter(!is.na(days), days>0, !is.na(src)) |>
  dplyr::count(group, src) |>
  dplyr::group_by(group) |>
  dplyr::mutate(pct = 100*n/sum(n)) |>
  dplyr::ungroup()


# --------------------- (5) Flux Sankey Source -> Groupe ---------------
# Pour chaque ménage, si un groupe est consommé (>0 j), on crée un lien (source -> groupe)
sankey_edges <- purrr::map2_dfr(freq_cols, src_cols, \(f,s) 
                                tibble(
                                  from   = norm_txt(df[[s]]),                      # libellé source (UTF-8)
                                  to     = norm_txt(f),                             # nom du groupe
                                  weight = as.numeric(!is.na(df[[f]]) & df[[f]] > 0)# 1 si consommé ≥1 j, sinon 0
                                )
) |>
  dplyr::filter(!is.na(from), weight > 0) |>                                        # garder seulement flux valides
  dplyr::count(from, to, wt = weight, name = "weight") |>                           # agréger les poids
  dplyr::mutate(
    from   = norm_txt(from),
    to     = norm_txt(to),
    weight = as.numeric(weight)
  )


# --------------------- (6) Co-consommation (co-occurrence) ------------
# Objectif : % de ménages qui consomment deux groupes A & B au moins 1 jour (co-occur)
bin01 <- df |> dplyr::mutate(across(all_of(freq_cols), ~ as.integer(!is.na(.x) & .x>=1)))
# ^ binaire 0/1 : 1 si le groupe est consommé ≥1 j, sinon 0 (ou NA devient 0 via as.integer(FALSE))

pairs <- t(combn(freq_cols, 2))  # toutes les paires uniques de groupes (A,B)

# Calcul du % pour chaque paire (A,B)
co_list <- apply(pairs, 1, \(p){
  tibble(g1=p[1], g2=p[2], pct=100*mean(bin01[[p[1]]]==1 & bin01[[p[2]]]==1, na.rm=TRUE))
}) |> dplyr::bind_rows()

# Diagonale : pour chaque groupe, % de ménages qui consomment ce groupe (≥1 j)
selfs <- tibble(g1=freq_cols, g2=freq_cols, pct = 100*colMeans(bin01[freq_cols]==1, na.rm=TRUE))

# Table finale (paires + diagonale) pour la heatmap de co-consommation
co_matrix <- dplyr::bind_rows(co_list, selfs)


