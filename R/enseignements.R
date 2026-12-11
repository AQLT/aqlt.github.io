# Génère les pages teaching/<année>/<dossier>/index.qmd et teaching/<année>/index.qmd
# à partir de la feuille "Sessions" de CV.xlsx.
# Pour ajouter une formation : ajouter une ligne dans la feuille, puis lancer render.R.
#
# Colonnes : Date (AAAA-MM-JJ), Dossier, Titre, Titre_liste (facultatif, titre dans la
# page de l'année), Organisme, Type ("formation" ou "atelier"), Logo (nom d'un fichier
# de img/logos/, sans extension), Site.

generer_enseignements <- function(fichier = "CV.xlsx", dossier = "teaching") {
  d <- openxlsx::read.xlsx(fichier, sheet = "Sessions")
  d <- d[!is.na(d$Date), ]
  d$Date <- as.Date(d$Date)
  d$Annee <- format(d$Date, "%Y")
  d$Titre_liste <- ifelse(is.na(d$Titre_liste), d$Titre, d$Titre_liste)
  mois <- c("Janvier", "Février", "Mars", "Avril", "Mai", "Juin", "Juillet",
            "Août", "Septembre", "Octobre", "Novembre", "Décembre")
  largeur_logo <- c(rte = "5%", ccomptes = "15%")
  entete <- "<!-- Fichier généré par R/enseignements.R depuis CV.xlsx (feuille Sessions) : ne pas modifier à la main. -->"

  doublons <- duplicated(d[, c("Annee", "Dossier")])
  if (any(doublons)) {
    stop("Sessions en double (même année et même dossier) : ",
         paste(d$Annee[doublons], d$Dossier[doublons], collapse = ", "))
  }

  # Les raccourcis {{< fa ... >}} cassent le tableau de teaching/index.qmd :
  # dans le titre des pages, l'icône R est remplacée par le texte "R".
  titre_yaml <- gsub("\\{\\{< fa brands r-project >\\}\\}", "R", d$Titre)
  titre_yaml <- gsub("\"", "\\\\\"", titre_yaml)

  for (i in seq_len(nrow(d))) {
    rep <- file.path(dossier, d$Annee[i], d$Dossier[i])
    dir.create(file.path(rep, "img"), recursive = TRUE, showWarnings = FALSE)
    logo <- file.path("img", "logos", paste0(d$Logo[i], ".png"))
    if (!file.exists(logo)) stop("Logo introuvable : ", logo)
    file.copy(logo, file.path(rep, "img", "logo.png"), overwrite = TRUE)
    lien <- if (identical(d$Type[i], "atelier")) "l'atelier" else "la formation"
    writeLines(c(
      "---",
      sprintf("title: \"%s\"", titre_yaml[i]),
      "lang: fr",
      sprintf("date: %s", format(d$Date[i], "%m/%d/%Y")),
      "date-format: \"MMM YYYY\"",
      "image: \"img/logo.png\"",
      "---",
      "",
      entete,
      "",
      sprintf("Site web associé à %s : [%s](%s).", lien, d$Site[i], d$Site[i])
    ), file.path(rep, "index.qmd"))
  }

  for (a in unique(d$Annee)) {
    s <- d[d$Annee == a, ]
    s <- s[order(s$Date, decreasing = TRUE), ]
    largeur <- ifelse(s$Logo %in% names(largeur_logo), largeur_logo[s$Logo], "10%")
    lignes <- sprintf("- %s %s : [%s](%s/) (%s)  ![](%s/img/logo.png){width=\"%s\"}\n",
                      mois[as.integer(format(s$Date, "%m"))], a, s$Titre_liste,
                      s$Dossier, s$Organisme, s$Dossier, largeur)
    writeLines(c(
      "---",
      "lang: fr",
      "language: ",
      " title-block-author-single: Auteur",
      "comments: false",
      "---",
      "",
      entete,
      "",
      paste("#", a),
      "",
      lignes
    ), file.path(dossier, a, "index.qmd"))
  }
  invisible(d)
}
