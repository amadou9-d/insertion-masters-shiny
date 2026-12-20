# ---------------------------------------------------------------------------
# Tableau de bord : insertion professionnelle des diplômés de master
# Lancer depuis la racine du projet : shiny::runApp()
# ---------------------------------------------------------------------------
library(shiny)
library(bslib)

source("R/donnees.R")
source("R/graphiques.R")

options(taille_police = 12)
donnees <- charger_donnees()

ANNEES        <- sort(unique(donnees$annee))
DERNIERE      <- max(ANNEES)
ETABLISSEMENTS <- sort(unique(donnees$etablissement[!donnees$national]))
ETAB_DEFAUT   <- "Sorbonne Université"

choix_disciplines <- function() {
  ref <- unique(donnees[donnees$code_discipline %in% CODES_DISCIPLINE,
                        c("code_discipline", "discipline")])
  ref <- ref[order(ref$discipline), ]
  domaines <- stats::setNames(names(LIBELLES_DOMAINE),
                              paste("Ensemble :", LIBELLES_DOMAINE))
  list("Domaines" = as.list(domaines),
       "Disciplines" = as.list(stats::setNames(ref$code_discipline, ref$discipline)))
}

choix_indicateur <- function(id) {
  selectInput(id, "Indicateur", choices = names(INDICATEURS))
}
choix_mois <- function(id) {
  radioButtons(id, "Situation après le diplôme",
               choices = c("30 mois" = 30, "18 mois" = 18), inline = TRUE)
}
choix_annee <- function(id) {
  selectInput(id, "Année d'obtention du diplôme", choices = rev(ANNEES), selected = DERNIERE)
}

note_lecture <- function(...) {
  div(class = "text-muted small mt-2", ...)
}

ui <- page_navbar(
  title = "Insertion des diplômés de master",
  theme = bs_theme(version = 5, bootswatch = "flatly", primary = "#2f6db3") |>
    bs_add_rules(".navbar .nav-link.active { color: #ffffff !important; font-weight: 600; }"),
  bg = "#1f3b57",
  fillable = FALSE,

  # --- 1. Vue nationale ------------------------------------------------------
  nav_panel(
    "Vue nationale",
    layout_sidebar(
      sidebar = sidebar(
        choix_indicateur("nat_indicateur"),
        choix_mois("nat_mois"),
        choix_annee("nat_annee"),
        note_lecture("Les indicateurs sont calculés sur les diplômés de nationalité française,",
                     "âgés de 30 ans ou moins et n'ayant pas poursuivi d'études.")
      ),
      layout_columns(
        fill = FALSE,
        value_box("Diplômés ayant répondu", textOutput("vb_reponses"),
                  theme = "primary", p(textOutput("vb_reponses_detail", inline = TRUE))),
        value_box("Discipline la mieux placée", textOutput("vb_meilleure"),
                  theme = "success", p(textOutput("vb_meilleure_detail", inline = TRUE))),
        value_box("Discipline la moins bien placée", textOutput("vb_moins"),
                  theme = "secondary", p(textOutput("vb_moins_detail", inline = TRUE)))
      ),
      card(card_header("Évolution par domaine"), plotOutput("nat_evolution", height = 420)),
      card(card_header("Comparaison des disciplines"), plotOutput("nat_disciplines", height = 480))
    )
  ),

  # --- 2. Comparaison des établissements -------------------------------------
  nav_panel(
    "Comparaison des établissements",
    layout_sidebar(
      sidebar = sidebar(
        choix_indicateur("cmp_indicateur"),
        selectInput("cmp_discipline", "Domaine ou discipline", choices = choix_disciplines(),
                    selected = "disc12"),
        choix_annee("cmp_annee"),
        choix_mois("cmp_mois"),
        selectInput("cmp_etab", "Établissement à mettre en évidence",
                    choices = ETABLISSEMENTS, selected = ETAB_DEFAUT),
        note_lecture("Les résultats non significatifs (effectifs trop faibles) ne sont pas",
                     "diffusés par le ministère : ces établissements n'apparaissent pas.")
      ),
      card(card_header("Classement"), plotOutput("cmp_classement", height = 900)),
      card(card_header("Détail et fiabilité des résultats"), DT::DTOutput("cmp_table"))
    )
  ),

  # --- 3. Focus établissement ------------------------------------------------
  nav_panel(
    "Focus établissement",
    layout_sidebar(
      sidebar = sidebar(
        selectInput("foc_etab", "Établissement", choices = ETABLISSEMENTS, selected = ETAB_DEFAUT),
        choix_indicateur("foc_indicateur"),
        choix_annee("foc_annee"),
        choix_mois("foc_mois"),
        selectInput("foc_discipline", "Évolution : domaine ou discipline",
                    choices = choix_disciplines(), selected = "disc12")
      ),
      uiOutput("foc_alerte"),
      card(card_header("Chaque discipline face à la moyenne nationale"),
           plotOutput("foc_disciplines", height = 470)),
      card(card_header("Évolution dans le temps"), plotOutput("foc_evolution", height = 420))
    )
  ),

  # --- 4. Méthodologie -------------------------------------------------------
  nav_panel(
    "Méthodologie",
    card(
      card_body(
        h4("Source"),
        p("Ministère de l'Enseignement supérieur et de la Recherche (SIES) : enquête nationale",
          "d'insertion professionnelle des diplômés de master, menée chaque année auprès des",
          "diplômés 18 et 30 mois après l'obtention de leur diplôme (promotions 2010 à 2020).",
          "Données publiées sous Licence Ouverte 2.0 sur",
          a("data.enseignementsup-recherche.gouv.fr",
            href = "https://data.enseignementsup-recherche.gouv.fr/explore/dataset/fr-esr-insertion_professionnelle-master/",
            target = "_blank")),
        h4("Définitions"),
        tags$ul(
          tags$li(strong("Taux d'insertion :"), "part des diplômés en emploi parmi les diplômés",
                  "présents sur le marché du travail (en emploi ou en recherche d'emploi).",
                  "Les inactifs ne sont pas pris en compte."),
          tags$li(strong("Salaire net médian :"), "salaire mensuel net médian des diplômés",
                  "occupant un emploi à temps plein."),
          tags$li(strong("Emplois cadres, stables, à temps plein, hors région :"),
                  "parts calculées parmi les diplômés en emploi.")
        ),
        h4("Traitement des données"),
        tags$ul(
          tags$li("Les valeurs « ns » (non significatif) et « nd » (non disponible) sont traitées",
                  "comme manquantes : elles ne sont ni affichées ni remplacées."),
          tags$li("Les lignes « Ensemble » correspondent aux domaines ; elles ne sont jamais",
                  "additionnées aux disciplines, pour éviter les doubles comptes."),
          tags$li("Les résultats signalés comme fragiles par le ministère (taux de réponse",
                  "inférieur à 50 %) sont affichés avec un avertissement."),
          tags$li("Contrôles réalisés à la préparation : absence de doublons et taux compris",
                  "entre 0 et 100 %.")
        ),
        h4("Précautions de lecture"),
        tags$ul(
          tags$li("Les écarts entre établissements reflètent aussi le contexte économique",
                  "régional et la composition des formations, pas seulement la qualité des masters."),
          tags$li("Les fusions d'universités (par exemple Sorbonne Université, créée en 2018)",
                  "limitent les comparaisons sur longue période."),
          tags$li("La situation à 30 mois des diplômés 2018 est observée en décembre 2020,",
                  "en pleine crise sanitaire.")
        )
      )
    )
  ),
  nav_spacer(),
  nav_item(a("Code source", href = "https://github.com/amadou9-d/insertion-masters-shiny",
             target = "_blank"))
)


server <- function(input, output, session) {

  # --- Vue nationale ---------------------------------------------------------
  nationales <- reactive({
    col <- colonne_de(input$nat_indicateur)
    donnees |>
      dplyr::filter(national, code_discipline %in% CODES_DISCIPLINE,
                    annee == as.integer(input$nat_annee),
                    mois == as.integer(input$nat_mois)) |>
      dplyr::mutate(valeur = .data[[col]]) |>
      dplyr::filter(!is.na(valeur))
  })

  output$vb_reponses <- renderText({
    n <- donnees |>
      dplyr::filter(national, niveau == "Domaine",
                    annee == as.integer(input$nat_annee), mois == as.integer(input$nat_mois)) |>
      dplyr::pull(nb_reponses) |> sum(na.rm = TRUE)
    format(n, big.mark = " ")
  })
  output$vb_reponses_detail <- renderText(
    paste0("diplômés ", input$nat_annee, ", interrogés à ", input$nat_mois, " mois"))

  extreme <- function(fun) {
    tab <- nationales()
    if (nrow(tab) == 0) return(NULL)
    tab[fun(tab$valeur), ]
  }
  output$vb_meilleure <- renderText({ e <- extreme(which.max); if (is.null(e)) "–" else e$discipline })
  output$vb_meilleure_detail <- renderText({
    e <- extreme(which.max); if (is.null(e)) "" else
      paste(input$nat_indicateur, ":", format_valeur(e$valeur, unite_de(input$nat_indicateur)))
  })
  output$vb_moins <- renderText({ e <- extreme(which.min); if (is.null(e)) "–" else e$discipline })
  output$vb_moins_detail <- renderText({
    e <- extreme(which.min); if (is.null(e)) "" else
      paste(input$nat_indicateur, ":", format_valeur(e$valeur, unite_de(input$nat_indicateur)))
  })

  output$nat_evolution <- renderPlot(
    evolution_domaines(donnees, input$nat_indicateur, as.integer(input$nat_mois)), res = 96)
  output$nat_disciplines <- renderPlot(
    disciplines_nationales(donnees, input$nat_indicateur,
                           as.integer(input$nat_annee), as.integer(input$nat_mois)), res = 96)

  # --- Comparaison -------------------------------------------------------------
  output$cmp_classement <- renderPlot(
    classement_etablissements(donnees, input$cmp_indicateur, as.integer(input$cmp_annee),
                              as.integer(input$cmp_mois), input$cmp_discipline,
                              input$cmp_etab), res = 96)

  output$cmp_table <- DT::renderDT({
    tab <- donnees_classement(donnees, input$cmp_indicateur, as.integer(input$cmp_annee),
                              as.integer(input$cmp_mois), input$cmp_discipline) |>
      dplyr::arrange(dplyr::desc(national), dplyr::desc(valeur)) |>
      dplyr::transmute(`Établissement` = etablissement,
                       !!input$cmp_indicateur := valeur,
                       `Nombre de réponses` = nb_reponses,
                       `Taux de réponse (%)` = taux_reponse,
                       `Fiabilité` = dplyr::if_else(is.na(valeur) & fiabilite == "Fiable",
                                                    "Non diffusé (effectif trop faible)", fiabilite))
    DT::datatable(tab, rownames = FALSE, options = list(pageLength = 10, language = list(
      search = "Rechercher :", lengthMenu = "Afficher _MENU_ lignes",
      info = "Lignes _START_ à _END_ sur _TOTAL_",
      paginate = list(previous = "Précédent", `next` = "Suivant"))))
  })

  # --- Focus établissement -----------------------------------------------------
  output$foc_alerte <- renderUI({
    fragile <- donnees |>
      dplyr::filter(etablissement == input$foc_etab, annee == as.integer(input$foc_annee),
                    mois == as.integer(input$foc_mois), fiabilite != "Fiable")
    if (nrow(fragile) == 0) return(NULL)
    div(class = "alert alert-warning",
        strong("Résultats à interpréter avec prudence : "),
        paste0(paste(unique(fragile$fiabilite), collapse = " ; "), "."),
        "Les disciplines concernées ne sont pas toutes affichées.")
  })
  output$foc_disciplines <- renderPlot(
    focus_etablissement(donnees, input$foc_etab, input$foc_indicateur,
                        as.integer(input$foc_annee), as.integer(input$foc_mois)), res = 96)
  output$foc_evolution <- renderPlot(
    evolution_etablissement(donnees, input$foc_etab, input$foc_discipline,
                            input$foc_indicateur, as.integer(input$foc_mois)), res = 96)
}

shinyApp(ui, server)
