# Mise à jour complète du site à partir de CV.xlsx.
# Variables d'environnement :
#   CV_VERIFIER_LIENS=false  pour ne pas tester les liens (plus rapide, hors ligne)

source("R/enseignements.R")
source("R/verifications.R")

# 1. Pages teaching/ générées depuis la feuille "Sessions"
generer_enseignements()

# 2. Export CSV des feuilles (suivi des modifications avec git)
exporter_csv()

# 3. Contrôles (avertissements seulement) : version de Quarto identique au workflow GitHub,
#    cohérence des données, liens
verifier_version_quarto()
verifier_donnees()
if (!identical(tolower(Sys.getenv("CV_VERIFIER_LIENS")), "false")) {
  verifier_liens()
}

# 4. Rendu des deux versions du site
quarto::quarto_render(profile = "fr", as_job = FALSE)
quarto::quarto_render(profile = "en", as_job = FALSE)
