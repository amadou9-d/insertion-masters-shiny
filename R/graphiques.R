# ---------------------------------------------------------------------------
# Graphiques de l'application et de la note d'analyse (ggplot2)
# ---------------------------------------------------------------------------

COULEURS_DOMAINE <- c(
  "Droit, économie, gestion"      = "#2f6db3",
  "Lettres, langues, arts"        = "#c0504d",
  "Sciences humaines et sociales" = "#e39b2d",
  "Sciences, technologies, santé" = "#3a9a6b",
  "Masters enseignement"          = "#7a5ea8"
)
COULEUR_ETAB     <- "#c0392b"
COULEUR_NATIONAL <- "#7f8c8d"
COULEUR_AUTRES   <- "#b8c7d9"

theme_note <- function(base_size = getOption("taille_police", 13)) {
  ggplot2::theme_minimal(base_size = base_size) +
    ggplot2::theme(
      plot.title         = ggplot2::element_text(face = "bold", size = 14),
      plot.title.position = "plot",
      plot.caption       = ggplot2::element_text(colour = "grey45", size = 9, hjust = 0),
      plot.caption.position = "plot",
      panel.grid.minor   = ggplot2::element_blank(),
      legend.position    = "bottom",
      legend.title       = ggplot2::element_blank()
    )
}

SOURCE <- "Source : MESR-SIES, enquête d'insertion professionnelle des diplômés de master."

unite_de  <- function(indicateur) INDICATEURS[[indicateur]]$unite
colonne_de <- function(indicateur) INDICATEURS[[indicateur]]$col

format_valeur <- function(x, unite) {
  if (unite == "€") paste0(format(round(x), big.mark = " ", trim = TRUE), " €")
  else paste0(round(x), " %")
}

echelle_y <- function(unite) {
  if (unite == "€") scales::label_number(suffix = " €", big.mark = " ")
  else scales::label_number(suffix = " %")
}

graphique_vide <- function(message) {
  ggplot2::ggplot() +
    ggplot2::annotate("text", x = 0, y = 0, label = message, size = 5, colour = "grey40") +
    ggplot2::theme_void()
}


# 1. Évolution nationale par domaine -----------------------------------------
evolution_domaines <- function(d, indicateur, mois) {
  col <- colonne_de(indicateur)
  donnees <- d |>
    dplyr::filter(national, niveau == "Domaine", mois == !!mois) |>
    dplyr::mutate(domaine = LIBELLES_DOMAINE[code_discipline], valeur = .data[[col]]) |>
    dplyr::filter(!is.na(valeur))
  if (nrow(donnees) == 0) return(graphique_vide("Indicateur non disponible pour cette sélection"))

  ggplot2::ggplot(donnees, ggplot2::aes(annee, valeur, colour = domaine)) +
    ggplot2::geom_line(linewidth = 1.1) +
    ggplot2::geom_point(size = 2) +
    ggplot2::scale_colour_manual(values = COULEURS_DOMAINE) +
    ggplot2::scale_x_continuous(breaks = 2010:2020) +
    ggplot2::scale_y_continuous(labels = echelle_y(unite_de(indicateur))) +
    ggplot2::labs(title = paste0(indicateur, " à ", mois, " mois, par domaine"),
                  x = "Année d'obtention du diplôme", y = NULL, caption = SOURCE) +
    ggplot2::guides(colour = ggplot2::guide_legend(ncol = 3)) +
    theme_note()
}


# 2. Disciplines au niveau national, pour une année ----------------------------
disciplines_nationales <- function(d, indicateur, annee, mois) {
  col <- colonne_de(indicateur)
  donnees <- d |>
    dplyr::filter(national, code_discipline %in% CODES_DISCIPLINE,
                  annee == !!annee, mois == !!mois) |>
    dplyr::mutate(valeur = .data[[col]]) |>
    dplyr::filter(!is.na(valeur))
  if (nrow(donnees) == 0) return(graphique_vide("Indicateur non disponible pour cette sélection"))

  unite <- unite_de(indicateur)
  ggplot2::ggplot(donnees, ggplot2::aes(valeur, forcats::fct_reorder(discipline, valeur),
                                        fill = domaine_court)) +
    ggplot2::geom_col(width = 0.7) +
    ggplot2::geom_text(ggplot2::aes(label = vapply(valeur, format_valeur, "", unite)),
                       hjust = -0.1, size = 3.6) +
    ggplot2::scale_fill_manual(values = COULEURS_DOMAINE) +
    ggplot2::scale_x_continuous(labels = echelle_y(unite), breaks = scales::breaks_pretty(4),
                                expand = ggplot2::expansion(mult = c(0, 0.15))) +
    ggplot2::labs(title = paste0(indicateur, " par discipline, diplômés ", annee,
                                 " à ", mois, " mois"),
                  x = NULL, y = NULL, caption = SOURCE) +
    ggplot2::guides(fill = ggplot2::guide_legend(ncol = 2)) +
    theme_note() +
    ggplot2::theme(legend.justification = "right")
}


# 3. Classement des établissements --------------------------------------------
donnees_classement <- function(d, indicateur, annee, mois, code_discipline) {
  col <- colonne_de(indicateur)
  d |>
    dplyr::filter(annee == !!annee, mois == !!mois, code_discipline == !!code_discipline) |>
    dplyr::mutate(valeur = .data[[col]]) |>
    dplyr::select(etablissement, national, valeur, nb_reponses, taux_reponse, fiabilite)
}

classement_etablissements <- function(d, indicateur, annee, mois, code_discipline,
                                      etab_surligne = NULL) {
  tab <- donnees_classement(d, indicateur, annee, mois, code_discipline)
  ref <- tab$valeur[tab$national]
  etabs <- tab |> dplyr::filter(!national, !is.na(valeur))
  if (nrow(etabs) == 0) return(graphique_vide("Aucun résultat diffusé pour cette sélection"))
  if (length(ref) != 1 || is.na(ref)) ref <- stats::median(etabs$valeur)

  unite <- unite_de(indicateur)
  etabs <- etabs |>
    dplyr::mutate(groupe = dplyr::case_when(
      etablissement %in% etab_surligne ~ "Établissement sélectionné",
      valeur >= ref                    ~ "Au-dessus ou au niveau national",
      TRUE                             ~ "En dessous du niveau national"))
  # Écart à la valeur nationale : l'axe ne part pas de zéro pour rendre
  # visibles des écarts de quelques points.
  ggplot2::ggplot(etabs, ggplot2::aes(y = forcats::fct_reorder(etablissement, valeur))) +
    ggplot2::geom_vline(xintercept = ref, linetype = "dashed", colour = COULEUR_NATIONAL) +
    ggplot2::geom_segment(ggplot2::aes(x = ref, xend = valeur, yend = etablissement),
                          colour = "grey80", linewidth = 0.8) +
    ggplot2::geom_point(ggplot2::aes(x = valeur, colour = groupe), size = 2.8) +
    ggplot2::scale_colour_manual(values = c("Établissement sélectionné" = COULEUR_ETAB,
                                            "Au-dessus ou au niveau national" = "#2f6db3",
                                            "En dessous du niveau national" = COULEUR_AUTRES)) +
    ggplot2::scale_x_continuous(labels = echelle_y(unite)) +
    ggplot2::labs(title = paste0(indicateur, " : ", nrow(etabs), " établissements"),
                  subtitle = paste0("Écart à la valeur nationale (ligne pointillée : ",
                                    format_valeur(ref, unite), ")"),
                  x = NULL, y = NULL, caption = SOURCE) +
    theme_note() +
    ggplot2::theme(axis.text.y = ggplot2::element_text(size = 9))
}


# 4. Focus établissement : chaque discipline comparée à la France ------------
donnees_focus <- function(d, etablissement, indicateur, annee, mois) {
  col <- colonne_de(indicateur)
  tab <- d |>
    dplyr::filter(etablissement %in% c(!!etablissement, NATIONAL),
                  code_discipline %in% CODES_DISCIPLINE,
                  annee == !!annee, mois == !!mois) |>
    dplyr::mutate(valeur = .data[[col]],
                  qui = dplyr::if_else(national, "France", "etab")) |>
    dplyr::select(discipline, domaine_court, qui, valeur, nb_reponses, fiabilite)
  if (!all(c("etab", "France") %in% tab$qui)) return(tab[0, ])
  tab |>
    tidyr::pivot_wider(names_from = qui, values_from = c(valeur, nb_reponses, fiabilite)) |>
    dplyr::filter(!is.na(valeur_etab), !is.na(valeur_France)) |>
    dplyr::mutate(ecart = valeur_etab - valeur_France)
}

focus_etablissement <- function(d, etablissement, indicateur, annee, mois) {
  tab <- donnees_focus(d, etablissement, indicateur, annee, mois)
  if (nrow(tab) == 0) return(graphique_vide("Aucun résultat diffusé pour cet établissement"))

  unite <- unite_de(indicateur)
  tab <- dplyr::mutate(tab, discipline = forcats::fct_reorder(discipline, valeur_etab))
  ggplot2::ggplot(tab, ggplot2::aes(y = discipline)) +
    ggplot2::geom_segment(ggplot2::aes(x = valeur_France, xend = valeur_etab, yend = discipline),
                          colour = "grey75", linewidth = 1.2) +
    ggplot2::geom_point(ggplot2::aes(x = valeur_France, colour = "France entière"), size = 3.5) +
    ggplot2::geom_point(ggplot2::aes(x = valeur_etab, colour = etablissement), size = 3.5) +
    ggplot2::scale_colour_manual(values = stats::setNames(c(COULEUR_NATIONAL, COULEUR_ETAB),
                                                          c("France entière", etablissement))) +
    ggplot2::scale_x_continuous(labels = echelle_y(unite)) +
    ggplot2::labs(title = paste0(indicateur, " par discipline : ", etablissement, " et France"),
                  subtitle = paste0("Diplômés ", annee, ", situation à ", mois, " mois"),
                  x = NULL, y = NULL, caption = SOURCE) +
    theme_note()
}


# 5. Évolution d'un établissement dans une discipline -------------------------
evolution_etablissement <- function(d, etablissement, code_discipline, indicateur, mois) {
  col <- colonne_de(indicateur)
  donnees <- d |>
    dplyr::filter(etablissement %in% c(!!etablissement, NATIONAL),
                  code_discipline == !!code_discipline, mois == !!mois) |>
    dplyr::mutate(valeur = .data[[col]],
                  serie = dplyr::if_else(national, "France entière", etablissement)) |>
    dplyr::filter(!is.na(valeur))
  if (!any(!donnees$national)) return(graphique_vide("Aucun résultat diffusé pour cette discipline"))

  ggplot2::ggplot(donnees, ggplot2::aes(annee, valeur, colour = serie)) +
    ggplot2::geom_line(linewidth = 1.1) +
    ggplot2::geom_point(size = 2.5) +
    ggplot2::scale_colour_manual(values = stats::setNames(c(COULEUR_NATIONAL, COULEUR_ETAB),
                                                          c("France entière", etablissement))) +
    ggplot2::scale_x_continuous(breaks = 2010:2020) +
    ggplot2::scale_y_continuous(labels = echelle_y(unite_de(indicateur))) +
    ggplot2::labs(title = paste0(indicateur, " à ", mois, " mois : évolution"),
                  x = "Année d'obtention du diplôme", y = NULL, caption = SOURCE) +
    theme_note()
}
