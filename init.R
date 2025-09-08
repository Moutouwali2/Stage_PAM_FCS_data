# -- Packages --
libs <- c("shiny","tidyverse","highcharter","bslib")
invisible(lapply(libs, require, character.only = TRUE))

# -- Paramètres WFP --
weights <- c(FCSStap=2, FCSPulse=3, FCSDairy=4, FCSPr=4, FCSVeg=1, FCSFruit=1,
             FCSFat=0.5, FCSSugar=0.5, FCSCond=0)
thresholds <- c(poor=21, borderline=35)
sr_map <- c(`100`="Production propre",`200`="Chasse/pêche",`300`="Cueillette",
            `400`="Prêt/Emprunt",`500`="Acheté",`600`="Crédit",`700`="Mendier",
            `800`="Échange",`900`="Cadeaux famille/amis",`999`="Autre",`1000`="Aide alimentaire")

# -- Colonnes attendues --
freq_cols <- names(weights)

# -- Utilitaires --
clip07 <- function(x) pmax(pmin(x,7),0)
to_num  <- function(x) suppressWarnings(as.numeric(x))
std_na  <- function(z){ z <- trimws(tolower(as.character(z))); z[z %in% c("","na","n/a","nan")] <- NA; z }
norm_txt <- function(x) enc2utf8(as.character(x))   # normalisation UTF-8 (Windows safe)

# -- Lire le CSV (1er .csv dans data/) --
csv_path <- list.files("data", "\\.csv$", full.names = TRUE)[1]
stopifnot(!is.na(csv_path))
df <- readr::read_csv(csv_path, show_col_types = FALSE)

# -- Détecter automatiquement les colonnes "source" (SRf/SR/Source) --
possible_suffixes <- c("_SRf","_SR","_Source","_source")
src_cols_map <- setNames(rep(NA_character_, length(freq_cols)), freq_cols)
for (suf in possible_suffixes) {
  cand <- paste0(freq_cols, suf)
  present <- cand[cand %in% names(df)]
  if (length(present)) {
    grp <- sub(paste0(suf,"$"), "", present)
    src_cols_map[grp] <- present
  }
}
if (anyNA(src_cols_map)) {
  stop("Colonnes source manquantes pour : ",
       paste(names(src_cols_map)[is.na(src_cols_map)], collapse=", "),
       "\nColonnes disponibles : ", paste(names(df), collapse=", "))
}
src_cols <- unname(src_cols_map[freq_cols])

# -- Nettoyage minimal (aligné WFP) --
df <- df |>
  mutate(across(all_of(freq_cols),
                ~ clip07(to_num(stringr::str_extract(as.character(.x), "-?\\d+"))))) |>
  mutate(across(all_of(src_cols), std_na)) |>
  mutate(across(all_of(src_cols), ~ ifelse(.x %in% names(sr_map), .x, NA))) |>
  mutate(across(all_of(src_cols), ~ factor(sr_map[.x], levels=unique(sr_map))))

# -- FCS (NA => score NA, pas d'imputation) --
freq_mat <- as.matrix(df[freq_cols])
df$FCS_score <- as.numeric(freq_mat %*% weights[freq_cols])   # produit matriciel (NA -> NA)
df$FCS_cat <- dplyr::case_when(
  is.na(df$FCS_score) ~ "Non calculable",
  df$FCS_score <= thresholds["poor"] ~ "Poor",
  df$FCS_score <= thresholds["borderline"] ~ "Borderline",
  TRUE ~ "Acceptable"
)

# --------------------- Jeux dérivés pour les visuels ---------------------

# 1) Heatmap 0..7
dist_days <- tidyr::expand_grid(group=freq_cols, day=0:7) |>
  dplyr::left_join(
    df |>
      tidyr::pivot_longer(all_of(freq_cols), names_to="group", values_to="days") |>
      dplyr::filter(!is.na(days)) |>
      dplyr::count(group, days) |>
      dplyr::group_by(group) |>
      dplyr::mutate(pct = 100*n/sum(n)) |>
      dplyr::ungroup() |>
      dplyr::rename(day=days),
    by=c("group","day")
  ) |>
  dplyr::mutate(pct = tidyr::replace_na(pct, 0))

# 2) Intensité 0 / 1–2 / 3–4 / 5–7
bin_days <- function(x) cut(x, breaks=c(-Inf,0,2,4,7), labels=c("0","1-2","3-4","5-7"))
intensity <- df |>
  tidyr::pivot_longer(all_of(freq_cols), names_to="group", values_to="days") |>
  dplyr::mutate(bin = bin_days(days)) |>
  dplyr::filter(!is.na(bin)) |>
  dplyr::count(group, bin) |>
  dplyr::group_by(group) |>
  dplyr::mutate(pct = 100*n/sum(n)) |>
  dplyr::ungroup()

# 3) Diversité (# groupes consommés ≥1 j)
diversity <- df |>
  dplyr::transmute(divers = rowSums(across(all_of(freq_cols), ~ as.integer(!is.na(.x) & .x>=1))))

# 4) Sources SRf empilées
sr_share <- purrr::map2_dfr(freq_cols, src_cols, \(f,s) tibble(group=f, days=df[[f]], src=df[[s]])) |>
  dplyr::filter(!is.na(days), days>0, !is.na(src)) |>
  dplyr::count(group, src) |>
  dplyr::group_by(group) |>
  dplyr::mutate(pct = 100*n/sum(n)) |>
  dplyr::ungroup()

# 5) Sankey SRf -> Groupe (flux ménages qui ont consommé >0 jour)
sankey_edges <- purrr::map2_dfr(freq_cols, src_cols, \(f,s) 
                                tibble(
                                  from   = norm_txt(df[[s]]),
                                  to     = norm_txt(f),
                                  weight = as.numeric(!is.na(df[[f]]) & df[[f]] > 0)
                                )
) |>
  dplyr::filter(!is.na(from), weight > 0) |>
  dplyr::count(from, to, wt = weight, name = "weight") |>
  dplyr::mutate(
    from   = norm_txt(from),
    to     = norm_txt(to),
    weight = as.numeric(weight)
  )

# 6) Co-consommation (co-occurrence ≥1 j)
bin01 <- df |> dplyr::mutate(across(all_of(freq_cols), ~ as.integer(!is.na(.x) & .x>=1)))
pairs <- t(combn(freq_cols, 2))
co_list <- apply(pairs, 1, \(p){
  tibble(g1=p[1], g2=p[2], pct=100*mean(bin01[[p[1]]]==1 & bin01[[p[2]]]==1, na.rm=TRUE))
}) |> dplyr::bind_rows()
selfs <- tibble(g1=freq_cols, g2=freq_cols, pct = 100*colMeans(bin01[freq_cols]==1, na.rm=TRUE))
co_matrix <- dplyr::bind_rows(co_list, selfs)
