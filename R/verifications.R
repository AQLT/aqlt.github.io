# Export CSV de CV.xlsx (pour suivre les modifications avec git) et vérification des liens.

# Une feuille = un CSV dans _donnees/ (dossier ignoré par Quarto grâce au "_")
exporter_csv <- function(fichier = "CV.xlsx", dossier = "_donnees") {
  dir.create(dossier, showWarnings = FALSE)
  for (f in openxlsx::getSheetNames(fichier)) {
    d <- openxlsx::read.xlsx(fichier, sheet = f)
    if (is.null(d)) next
    utils::write.csv(d, file.path(dossier, paste0(f, ".csv")),
                     row.names = FALSE, na = "", fileEncoding = "UTF-8")
  }
}

# Contrôles de cohérence de CV.xlsx : renvoie (et affiche) la liste des problèmes,
# sans arrêter le rendu.
verifier_donnees <- function(fichier = "CV.xlsx") {
  pb <- character()
  signaler <- function(feuille, lignes, texte) {
    if (length(lignes)) pb <<- c(pb, sprintf("[%s] ligne(s) %s : %s", feuille,
                                              paste(lignes + 1, collapse = ", "), texte))
  }
  lire <- function(f) openxlsx::read.xlsx(fichier, sheet = f)
  feuilles <- openxlsx::getSheetNames(fichier)

  # Colonnes attendues par R/cv.R et R/enseignements.R
  attendu <- list(
    Experience = c("Date", "Date_en", "Intitulé", "Intitulé_en", "Lieu", "Lieu_en"),
    Formations = c("Date", "Intitulé", "Intitulé_en", "Lieu", "Lieu_en", "Détails", "Détails_en", "Résumé", "Summary"),
    Publications = c("Titre", "Résumé", "Title", "Summary"),
    Interventions = c("Mois", "Annee", "Titre", "Lieu", "url", "Auteurs", "Titre_en", "Auteurs_en"),
    Enseignements = c("Date", "Intitulé", "Intitulé_en", "Lieu", "Lieu_en"),
    Cooperations = c("Année", "Lieu", "Lien_en", "Descriptif", "Descriptif_en"),
    Sessions = c("Date", "Dossier", "Titre", "Organisme", "Type", "Logo", "Site")
  )
  for (f in names(attendu)) {
    if (!f %in% feuilles) { pb <- c(pb, sprintf("[%s] feuille absente", f)); next }
    manque <- setdiff(attendu[[f]], names(lire(f)))
    if (length(manque)) pb <- c(pb, sprintf("[%s] colonne(s) absente(s) : %s", f, paste(manque, collapse = ", ")))
  }

  for (f in intersect(feuilles, names(attendu))) {
    d <- lire(f)
    if (is.null(d)) next
    txt <- as.data.frame(lapply(d, as.character), check.names = FALSE)
    # Caractères parasites (retour à la ligne Excel, double point...)
    for (n in names(txt)) {
      signaler(f, which(grepl("_x000B_|\v", txt[[n]])), sprintf("%s contient un retour à la ligne Excel (_x000B_)", n))
      signaler(f, which(grepl("[^.]\\.\\.$|[^.]\\.\\.[^.]", txt[[n]])), sprintf("%s contient \"..\"", n))
    }
    if ("HAL" %in% names(d)) {
      signaler(f, which(!is.na(d$HAL) & !grepl("^https://([a-z-]+\\.)?hal\\.science/", d$HAL)),
               "HAL doit être une adresse https://….hal.science/…")
    }
    # Dates anglaises cohérentes avec les dates françaises (mêmes années)
    if (all(c("Date", "Date_en") %in% names(d))) {
      annees <- function(x) vapply(regmatches(x, gregexpr("\\d{4}", x)), paste, "", collapse = "-")
      ko <- which(!is.na(d$Date_en) & annees(d$Date) != annees(d$Date_en))
      signaler(f, ko, "les années de Date et Date_en diffèrent")
    }
    # Résumé français sans traduction
    if (all(c("Résumé", "Summary") %in% names(d))) {
      signaler(f, which(!is.na(d$Résumé) & is.na(d$Summary)), "Résumé sans Summary (version anglaise)")
    }
  }

  if ("Interventions" %in% feuilles) {
    d <- lire("Interventions")
    signaler("Interventions", which(is.na(d$Mois) | !d$Mois %in% 1:12), "Mois absent ou invalide")
    signaler("Interventions", which(is.na(d$Annee) | d$Annee < 2000 | d$Annee > 2100), "Annee absente ou invalide")
    signaler("Interventions", which(!is.na(d$url) & !grepl("^https?://", d$url)), "url invalide")
  }
  if ("Sessions" %in% feuilles) {
    d <- lire("Sessions")
    dates <- as.Date(d$Date, optional = TRUE)
    signaler("Sessions", which(is.na(dates)), "Date invalide (format attendu : AAAA-MM-JJ)")
    signaler("Sessions", which(!file.exists(file.path("img", "logos", paste0(d$Logo, ".png")))),
             "logo introuvable dans img/logos/")
    signaler("Sessions", which(is.na(d$Site)), "Site manquant")
  }

  if (length(pb)) {
    warning("Points à vérifier dans ", fichier, " :\n", paste("  ", pb, collapse = "\n"), call. = FALSE)
  } else {
    message(fichier, " : aucune incohérence détectée.")
  }
  invisible(pb)
}

# Liste les url présentes dans toutes les feuilles (cellules url ou liens markdown)
lister_liens <- function(fichier = "CV.xlsx") {
  liens <- character()
  for (f in openxlsx::getSheetNames(fichier)) {
    d <- openxlsx::read.xlsx(fichier, sheet = f)
    if (is.null(d)) next
    texte <- unlist(lapply(d, as.character))
    texte <- texte[!is.na(texte)]
    u <- regmatches(texte, gregexpr("https?://[^][)(<>\"[:space:]]+(\\([^)[:space:]]*\\)[^)(<>\"[:space:]]*)*", texte))
    liens <- c(liens, unlist(u))
  }
  unique(sub("[.,;]$", "", liens))
}

# Teste chaque lien et signale ceux qui ne répondent pas (n'arrête pas le rendu)
verifier_liens <- function(fichier = "CV.xlsx", delai = 15) {
  liens <- lister_liens(fichier)
  statut <- vapply(liens, function(u) {
    h <- curl::new_handle(nobody = TRUE, followlocation = TRUE, timeout = delai,
                          useragent = "Mozilla/5.0 (verification liens CV)")
    r <- tryCatch(curl::curl_fetch_memory(u, handle = h)$status_code, error = function(e) NA_integer_)
    if (is.na(r) || r >= 400) {
      # certains sites refusent les requêtes HEAD : on réessaie en GET
      h <- curl::new_handle(followlocation = TRUE, timeout = delai,
                            useragent = "Mozilla/5.0 (verification liens CV)")
      r <- tryCatch(curl::curl_fetch_memory(u, handle = h)$status_code, error = function(e) NA_integer_)
    }
    r
  }, integer(1))
  ko <- is.na(statut) | statut >= 400
  if (any(ko)) {
    warning("Liens en erreur dans ", fichier, " :\n",
            paste(sprintf("  [%s] %s", ifelse(is.na(statut[ko]), "pas de réponse", statut[ko]), liens[ko]),
                  collapse = "\n"), call. = FALSE)
  } else {
    message(length(liens), " liens vérifiés : tous répondent.")
  }
  invisible(data.frame(url = liens, statut = statut, row.names = NULL))
}

# Compare la version de Quarto installée avec celle fixée dans le workflow GitHub
# (.github/workflows/publish.yml, ligne "version:") : avertit si elles diffèrent,
# pour que le site en ligne soit généré comme la prévisualisation locale.
verifier_version_quarto <- function(workflow = ".github/workflows/publish.yml") {
  if (!file.exists(workflow)) return(invisible(NULL))
  lignes <- readLines(workflow, warn = FALSE)
  v_workflow <- sub(".*version:\\s*['\"]?([0-9.]+).*", "\\1",
                    grep("^\\s*version:\\s*['\"]?[0-9]", lignes, value = TRUE)[1])
  v_locale <- tryCatch(as.character(quarto::quarto_version()), error = function(e) NA)
  if (is.na(v_workflow) || is.na(v_locale)) {
    warning("Version de Quarto : comparaison impossible (locale = ", v_locale,
            ", workflow = ", v_workflow, ").", call. = FALSE)
  } else if (v_locale != v_workflow) {
    warning(sprintf(paste0(
      "Quarto local (%s) différent de la version du workflow GitHub (%s).\n",
      "Si le rendu local vous convient, mettez 'version: %s' dans %s avant de pousser."),
      v_locale, v_workflow, v_locale, workflow), call. = FALSE)
  } else {
    message("Quarto ", v_locale, " : même version en local et dans le workflow GitHub.")
  }
  invisible(c(locale = v_locale, workflow = v_workflow))
}
