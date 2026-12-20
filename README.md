# Insertion professionnelle des diplômés de master : tableau de bord R Shiny

Outil d'aide au pilotage construit sur les données ouvertes du ministère de l'Enseignement
supérieur et de la Recherche : **comment s'insèrent les diplômés de master, selon leur
discipline et leur université ?** Le projet comprend un tableau de bord interactif
**R Shiny** et une **note d'analyse** pour les décideurs.

![Vue nationale](captures/1_vue_nationale.png)

## Contenu du tableau de bord

| Onglet | Ce qu'il permet |
|---|---|
| **Vue nationale** | Évolution 2010-2020 de chaque indicateur par domaine, comparaison des disciplines |
| **Comparaison des établissements** | Positionnement des universités par rapport à la valeur nationale, avec la fiabilité de chaque résultat |
| **Focus établissement** | Chaque discipline d'une université face à la moyenne nationale, et son évolution dans le temps |
| **Méthodologie** | Source, définitions, traitement des données et précautions de lecture |

Huit indicateurs sont disponibles : taux d'insertion, salaire net médian, parts d'emplois
cadres, stables, à temps plein et hors région, parts de femmes et de boursiers, à 18 ou
30 mois après le diplôme.

<p>
  <img src="captures/2_comparaison.png" width="49%" alt="Comparaison des établissements">
  <img src="captures/3_focus.png" width="49%" alt="Focus établissement">
</p>

## Principaux résultats

La [note d'analyse](notes/note_analyse.md) détaille les résultats. En bref :

- **L'insertion est élevée et progresse** : à 30 mois, de 89 % en lettres, langues et arts
  à 98 % pour les masters enseignement (promotion 2020).
- **La crise sanitaire a laissé une trace passagère** : les diplômés 2018, interrogés en
  décembre 2020, ont vu leur taux d'insertion reculer de 2 à 4 points (sauf dans
  l'enseignement), avant un retour aux
  niveaux d'avant crise.
- **Les écarts entre disciplines portent surtout sur la qualité de l'emploi** : le taux
  d'insertion varie de 87 % à 98 %, mais le salaire net médian de 1 800 € à 2 500 €.

Tous les chiffres de la note sont **calculés par le code** (R Markdown) : ils se mettent à
jour automatiquement avec les données.

## Données et méthode

- **Source** : MESR-SIES, [enquête d'insertion professionnelle des diplômés de master](https://data.enseignementsup-recherche.gouv.fr/explore/dataset/fr-esr-insertion_professionnelle-master/),
  promotions 2010 à 2020, 95 établissements, sous Licence Ouverte 2.0.
- **Valeurs non diffusées** : « ns » (effectif trop faible) et « nd » (non disponible)
  sont traitées comme manquantes, jamais remplacées.
- **Pas de double compte** : les lignes « Ensemble » (domaines) ne sont jamais additionnées
  aux disciplines.
- **Fiabilité** : les résultats signalés comme fragiles par le ministère (taux de réponse
  inférieur à 50 %) sont affichés avec un avertissement.
- **Contrôles qualité** à la préparation : absence de doublons, taux compris entre 0 et 100 %.

## Structure du projet

```
insertion-masters-shiny/
├── app.R                       # application Shiny (interface et logique)
├── R/
│   ├── donnees.R               # lecture, nettoyage, contrôles qualité
│   └── graphiques.R            # graphiques réutilisés par l'application et la note
├── scripts/
│   └── preparer_donnees.R      # prépare data/insertion_masters.rds
├── notes/
│   ├── note_analyse.Rmd        # note d'analyse (source R Markdown)
│   └── note_analyse.md         # note générée, lisible sur GitHub
├── data/                       # données brutes du ministère et données préparées
├── captures/                   # captures d'écran du tableau de bord
└── installer_packages.R        # installation des packages
```

## Lancer le projet

Avec R (version 4.1 ou plus) et, idéalement, RStudio :

```r
source("installer_packages.R")          # une seule fois
source("scripts/preparer_donnees.R")    # prépare les données
shiny::runApp()                         # ouvre le tableau de bord
rmarkdown::render("notes/note_analyse.Rmd")  # régénère la note d'analyse
```

Si le fichier CSV est absent du dossier `data/`, le script de préparation le télécharge
depuis le portail du ministère.

## Compétences mobilisées

R (dplyr, tidyr, ggplot2), **R Shiny** et bslib, R Markdown, nettoyage et contrôle qualité
de données d'enquête, choix d'indicateurs, visualisation et rédaction d'une note de synthèse.

---
Projet réalisé par **Amadou Diallo**, Data Analyst / Data Scientist.
