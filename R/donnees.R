# ---------------------------------------------------------------------------
# Lecture et préparation des données d'insertion professionnelle des masters
# Source : MESR, enquête d'insertion professionnelle des diplômés de master
# ---------------------------------------------------------------------------

URL_SOURCE <- paste0(
  "https://data.enseignementsup-recherche.gouv.fr/api/explore/v2.1/catalog/",
  "datasets/fr-esr-insertion_professionnelle-master/exports/csv?delimiter=%3B"
)
CHEMIN_CSV <- "data/fr-esr-insertion_professionnelle-master.csv"
CHEMIN_RDS <- "data/insertion_masters.rds"

NATIONAL <- "Toutes universités et établissements assimilés"

# Lignes « ensemble » qui agrègent un domaine entier
CODES_DOMAINE <- c("disc01", "disc06", "disc07", "disc12", "disc18")
# Disciplines détaillées (Lettres, langues, arts et Masters enseignement
# n'ont pas de sous-discipline : on les garde telles quelles)
CODES_DISCIPLINE <- c("disc02", "disc03", "disc04", "disc05", "disc06", "disc08",
                      "disc09", "disc10", "disc11", "disc13", "disc14", "disc15",
                      "disc16", "disc17", "disc18")

LIBELLES_DOMAINE <- c(
  disc01 = "Droit, économie, gestion",
  disc06 = "Lettres, langues, arts",
  disc07 = "Sciences humaines et sociales",
  disc12 = "Sciences, technologies, santé",
  disc18 = "Masters enseignement"
)

# Indicateurs proposés dans l'application : libellé -> colonne et unité
INDICATEURS <- list(
  "Taux d'insertion"                 = list(col = "taux_insertion",     unite = "%"),
  "Salaire net médian (temps plein)" = list(col = "salaire_net_median", unite = "€"),
  "Part d'emplois cadres"            = list(col = "pct_cadre",          unite = "%"),
  "Part d'emplois stables"           = list(col = "pct_stables",        unite = "%"),
  "Part d'emplois à temps plein"     = list(col = "pct_temps_plein",    unite = "%"),
  "Part d'emplois hors région"       = list(col = "pct_hors_region",    unite = "%"),
  "Part de femmes"                   = list(col = "pct_femmes",         unite = "%"),
  "Part de boursiers"                = list(col = "pct_boursiers",      unite = "%")
)

NOMS_COLONNES <- c(
  "annee", "diplome", "num_etab", "etablissement", "etab_actuel", "code_academie",
  "academie", "code_domaine", "domaine", "code_discipline", "discipline", "situation",
  "remarque", "nb_reponses", "taux_reponse", "poids_discipline", "taux_insertion",
  "taux_emploi", "taux_emploi_salarie_fr", "pct_cadre_prof_inter", "pct_stables",
  "pct_temps_plein", "salaire_net_median", "salaire_brut_annuel", "pct_boursiers",
  "taux_chomage_regional", "salaire_median_regional", "pct_cadre", "pct_hors_region",
  "pct_femmes", "salaire_reg_q1", "salaire_reg_q3", "cle_etab", "cle_disc", "id_paysage"
)
COLONNES_NUMERIQUES <- NOMS_COLONNES[14:32]


telecharger_donnees <- function(chemin = CHEMIN_CSV) {
  dir.create(dirname(chemin), showWarnings = FALSE, recursive = TRUE)
  utils::download.file(URL_SOURCE, chemin, mode = "wb")
  invisible(chemin)
}


lire_donnees_brutes <- function(chemin = CHEMIN_CSV) {
  brut <- readr::read_delim(chemin, delim = ";",
                            col_types = readr::cols(.default = "c"),
                            locale = readr::locale(encoding = "UTF-8"),
                            progress = FALSE)
  stopifnot(ncol(brut) == length(NOMS_COLONNES))
  names(brut) <- NOMS_COLONNES
  brut
}


# Valeurs non diffusées : « ns » (non significatif, effectif trop faible),
# « nd » (non disponible) et « . » deviennent des valeurs manquantes.
en_nombre <- function(x) {
  x <- trimws(x)
  x[x %in% c("ns", "nd", ".", "")] <- NA
  suppressWarnings(as.numeric(x))
}


simplifier_remarque <- function(remarque) {
  dplyr::case_when(
    is.na(remarque)                          ~ "Fiable",
    grepl("plus fragiles", remarque)         ~ "Fragile (taux de réponse < 50 %)",
    grepl("pas particip", remarque)          ~ "Non participante",
    TRUE                                     ~ "Non exploitable"
  )
}


preparer_donnees <- function(brut) {
  brut |>
    dplyr::mutate(
      dplyr::across(dplyr::all_of(COLONNES_NUMERIQUES), en_nombre),
      annee     = as.integer(annee),
      mois      = as.integer(sub(" mois.*", "", situation)),
      national  = etablissement == NATIONAL,
      niveau    = dplyr::if_else(code_discipline %in% CODES_DOMAINE, "Domaine", "Discipline"),
      domaine_court = unname(LIBELLES_DOMAINE[dplyr::case_when(
        code_domaine == "DEG"  ~ "disc01", code_domaine == "LLA" ~ "disc06",
        code_domaine == "SHS"  ~ "disc07", code_domaine == "STS" ~ "disc12",
        code_domaine == "MEEF" ~ "disc18")]),
      fiabilite = simplifier_remarque(remarque)
    ) |>
    # disc19 et disc20 n'existent que pour 2011 (détail des masters enseignement)
    dplyr::filter(!code_discipline %in% c("disc19", "disc20"))
}


charger_donnees <- function() {
  if (file.exists(CHEMIN_RDS)) return(readRDS(CHEMIN_RDS))
  preparer_donnees(lire_donnees_brutes())
}


# Contrôles de qualité simples, affichés lors de la préparation
controler_donnees <- function(d) {
  cles <- dplyr::count(d, annee, mois, etablissement, code_discipline, diplome)
  list(
    lignes            = nrow(d),
    etablissements    = dplyr::n_distinct(d$etablissement[!d$national]),
    annees            = paste(range(d$annee), collapse = "-"),
    doublons          = sum(cles$n > 1),
    taux_insertion_hors_bornes = sum(d$taux_insertion < 0 | d$taux_insertion > 100, na.rm = TRUE),
    part_non_diffusee = round(100 * mean(is.na(d$taux_insertion[!d$national])), 1)
  )
}
