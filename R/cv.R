# Fonctions communes à cv.qmd (lang = "fr") et cv_en.qmd (lang = "en").
# Toutes les données viennent de CV.xlsx.
# Les fonctions cv_*() écrivent du markdown : à appeler dans un chunk `#| output: asis`.

cv_fichier <- "CV.xlsx"

# TRUE pour la page web, FALSE pour le CV complet en PDF (format typst)
cv_html <- function() !identical(knitr::pandoc_to(), "typst")

# Lit une feuille de CV.xlsx (lignes vides supprimées)
cv_lire <- function(feuille) {
  d <- openxlsx::read.xlsx(cv_fichier, sheet = feuille)
  d <- d[rowSums(!is.na(d)) > 0, , drop = FALSE]
  # En PDF, les icônes Font Awesome n'existent pas : l'icône R devient "R", les autres disparaissent
  if (!cv_html()) {
    for (j in which(vapply(d, is.character, logical(1)))) {
      d[[j]] <- gsub("\\{\\{<\\s*fa brands r-project\\s*>\\}\\}", "R", d[[j]])
      d[[j]] <- trimws(gsub("\\{\\{<\\s*fa [^>]*>\\}\\}\\s*", "", d[[j]]))
    }
  }
  d
}

# Colonne de la langue demandée : en anglais `x_en` (ou l'équivalent dans `en`),
# avec repli sur la version française si la cellule est vide.
cv_col <- function(d, x, lang, en = paste0(x, "_en")) {
  v <- d[[x]]
  if (lang == "en" && en %in% names(d)) {
    v_en <- d[[en]]
    v <- ifelse(is.na(v_en), v, v_en)
  }
  v
}

# Ajoute un point final si besoin (évite les "..")
cv_point <- function(x) {
  x <- trimws(x)
  ifelse(is.na(x), "", ifelse(grepl("[.!?]$", x), x, paste0(x, ".")))
}

# Dates homogènes : "2017 - 2019" -> "2017–2019", "2027-" -> "Depuis 2027" / "Since 2027"
cv_date <- function(x, lang = "fr") {
  x <- trimws(gsub("\\s*-\\s*", "-", x))
  depuis <- grepl("-$", x)
  x <- sub("-$", "", x)
  x <- gsub("-", "\u2013", x)
  ifelse(depuis, paste(if (lang == "en") "Since" else "Depuis", x), x)
}

# "**Intitulé**, lieu." : pas de virgule si le lieu commence par une parenthèse
cv_intitule_lieu <- function(intitule, lieu) {
  sep <- ifelse(grepl("^\\(", lieu), " ", ", ")
  cv_point(ifelse(is.na(lieu), sprintf("**%s**", intitule),
                  sprintf("**%s**%s%s", intitule, sep, lieu)))
}

# " [HAL](url)" si la colonne HAL est remplie et que le texte ne pointe pas déjà vers ce dépôt
cv_hal <- function(url, texte) {
  if (is.null(url)) return(rep("", length(texte)))
  id <- sub("v\\d+$", "", basename(sub("/$", "", url)))
  deja <- !is.na(url) & mapply(function(i, t) grepl(i, t, fixed = TRUE), id, texte)
  ifelse(is.na(url) | deja, "", sprintf(" [HAL](%s)", url))
}

# Bloc à deux colonnes : date (gauche) et texte (droite).
# En PDF : grille typst (le texte reste du markdown, converti par pandoc).
cv_ligne <- function(gauche, droite, largeur = 10) {
  if (!cv_html()) {
    gauche <- gsub("\n", " ", gauche)
    # espaces insécables (sauf avant la parenthèse) : pas d'espaces étirés par la justification
    gauche <- gsub(" (?!\\()", "\u00a0", gauche, perl = TRUE)
    cat(sprintf("::: {layout=\"[%s,%s]\"}\n", if (largeur == 10) 13 else 20, if (largeur == 10) 87 else 80))
    cat(sprintf(":::: {}\n%s\n::::\n\n:::: {}\n%s\n::::\n", gauche, droite))
    cat(":::\n\n")
    return(invisible())
  }
  cat(":::: {.columns}\n")
  classe <- if (largeur == 10) " .cv-date" else ""  # colonne de dates (pas les coopérations)
  cat(sprintf("::: {.column%s width=\"%s%%\"}\n%s\n:::\n", classe, largeur, gauche))
  cat(sprintf("::: {.column width=\"%s%%\"}\n%s\n:::\n", 100 - largeur, droite))
  cat("::::\n\n")
}

# Encadré repliable (résumés)
cv_resume <- function(texte, lang) {
  # Pas de résumés dans le CV complet en PDF (consultables sur le site)
  if (is.na(texte) || !cv_html()) return(invisible())
  cat("::: {.callout-resume .callout-warning collapse=true}\n")
  cat(if (lang == "en") "### Summary\n" else "### Résumé\n")
  cat(texte, "\n")
  cat(":::\n\n")
}

# Détails éventuels (liste à puces en markdown) sous l'intitulé du poste ou du diplôme
cv_avec_details <- function(texte, details) {
  if (is.null(details)) return(texte)
  ifelse(is.na(details), texte, paste0(texte, "\n\n", details))
}

cv_experience <- function(lang = "fr") {
  d <- cv_lire("Experience")
  texte <- cv_intitule_lieu(cv_col(d, "Intitulé", lang), cv_col(d, "Lieu", lang))
  texte <- cv_avec_details(texte, cv_col(d, "Détails", lang))
  date <- cv_date(cv_col(d, "Date", lang), lang)
  for (i in seq_len(nrow(d))) cv_ligne(date[i], texte[i])
}

cv_formation <- function(lang = "fr") {
  d <- cv_lire("Formations")
  texte <- cv_intitule_lieu(cv_col(d, "Intitulé", lang), cv_col(d, "Lieu", lang))
  texte <- cv_avec_details(texte, cv_col(d, "Détails", lang))
  resume <- if (lang == "en") d$Summary else d$Résumé
  date <- cv_date(cv_col(d, "Date", lang), lang)
  for (i in seq_len(nrow(d))) {
    cv_ligne(date[i], texte[i])
    cv_resume(resume[i], lang)
  }
}

cv_publications <- function(lang = "fr") {
  d <- cv_lire("Publications")
  if (lang == "en") {
    titre <- ifelse(is.na(d$Title), paste(d$Titre, "(French article)"), d$Title)
    resume <- d$Summary
  } else {
    titre <- d$Titre
    resume <- d$Résumé
  }
  hal <- cv_hal(d$HAL, d$Titre)
  for (i in seq_len(nrow(d))) {
    cat("*", paste0(cv_point(titre[i]), hal[i]), "\n\n")
    cv_resume(resume[i], lang)
  }
}

# Taille du public (colonne Audience, facultative) : "JSM (~4 700 participants)",
# ou "Joint Statistical Meetings (JSM, ~4 700 participants)" si le lieu finit par un sigle
cv_audience <- function(lieu, audience, lang = "fr") {
  if (is.null(audience)) return(lieu)
  n <- formatC(audience, format = "d", big.mark = if (lang == "en") "," else "\u00a0")
  public <- sprintf("~%s participants", n)
  ifelse(is.na(audience), lieu,
         ifelse(grepl("\\)$", lieu),
                paste0(sub("\\)$", "", lieu), ", ", public, ")"),
                sprintf("%s (%s)", lieu, public)))
}

# Les présentations d'un même titre sont regroupées sur une ligne,
# avec la liste des lieux (liés à leur url) dans l'ordre chronologique.
cv_interventions <- function(lang = "fr") {
  d <- cv_lire("Interventions")
  d$titre <- trimws(cv_col(d, "Titre", lang))
  d$auteurs <- cv_col(d, "Auteurs", lang)
  d$lieu <- cv_audience(d$Lieu, d$Audience, lang)
  d$lieu <- ifelse(is.na(d$url), d$lieu, sprintf("[%s](%s)", d$lieu, d$url))
  d$date <- d$Annee * 100 + d$Mois
  groupes <- split(d, d$titre)
  groupes <- groupes[order(-sapply(groupes, function(g) max(g$date)))]
  avec <- if (lang == "en") "With" else "Avec"
  for (g in groupes) {
    g <- g[order(g$date), ]
    annees <- unique(range(g$Annee))
    auteurs <- unique(na.omit(g$auteurs))
    debut <- if (length(auteurs)) sprintf("%s %s, ", avec, auteurs[1]) else ""
    lieux <- cv_point(paste(unique(g$lieu), collapse = ", "))
    hal <- unique(na.omit(g$HAL))
    hal <- if (length(hal)) cv_hal(hal[1], lieux) else ""
    cat(sprintf("- %s%s (%s), %s%s\n\n", debut, g$titre[1], paste(annees, collapse = "\u2013"), lieux, hal))
  }
}

cv_enseignements <- function(lang = "fr") {
  d <- cv_lire("Enseignements")
  texte <- cv_intitule_lieu(cv_col(d, "Intitulé", lang), cv_col(d, "Lieu", lang))
  date <- cv_date(cv_col(d, "Date", lang), lang)
  for (i in seq_len(nrow(d))) cv_ligne(date[i], texte[i])
}

cv_cooperations <- function(lang = "fr") {
  d <- cv_lire("Cooperations")
  # Plus récentes d'abord (année de début), l'ordre du fichier départageant les ex aequo
  debut <- as.numeric(substr(trimws(d$Année), 1, 4))
  d <- d[order(-debut, seq_len(nrow(d))), ]
  lieu <- cv_col(d, "Lieu", lang, en = "Lien_en")
  descriptif <- cv_point(cv_col(d, "Descriptif", lang))
  for (i in seq_len(nrow(d))) {
    cv_ligne(sprintf("**%s** (%s)", lieu[i], cv_date(d$Année[i], lang)), descriptif[i], largeur = 15)
  }
}
