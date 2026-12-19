# Prépare le fichier de données utilisé par l'application et la note.
# Usage (depuis la racine du projet) : Rscript scripts/preparer_donnees.R
source("R/donnees.R")

if (!file.exists(CHEMIN_CSV)) {
  message("Téléchargement des données depuis data.enseignementsup-recherche.gouv.fr")
  telecharger_donnees()
}

donnees <- preparer_donnees(lire_donnees_brutes())
controles <- controler_donnees(donnees)
str(controles)
stopifnot(controles$doublons == 0, controles$taux_insertion_hors_bornes == 0)

saveRDS(donnees, CHEMIN_RDS)
message("Données préparées : ", CHEMIN_RDS)
