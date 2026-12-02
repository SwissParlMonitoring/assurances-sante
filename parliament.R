collecter_avec_reessai <- function(requete) {
  delais <- c(0L, 3L, 10L, 30L)
  for (delai in delais) {
    if (delai > 0L) Sys.sleep(delai)
    reponse <- tryCatch(requete(), error = identity)
    if (!inherits(reponse, "error")) return(reponse)

    message_erreur <- conditionMessage(reponse)
    if (!grepl("\\((429|5[0-9]{2})\\)", message_erreur) || delai == max(delais)) {
      stop(reponse)
    }
    cat("Nouvelle tentative après une erreur HTTP du Parlement:\n", message_erreur, "\n")
  }
}

collecter_sessions <- function(sessions, collecter) {
  if (Sys.getenv("CI") != "true") return(lapply(sessions, collecter))

  resultats <- parallel::mclapply(sessions, function(session) {
    httr::handle_reset("https://ws.parlament.ch/")
    list(donnees = collecter(session))
  }, mc.cores = 4L, mc.preschedule = FALSE)

  erreurs <- vapply(resultats, inherits, logical(1), "try-error")
  if (any(erreurs)) stop(as.character(resultats[[which(erreurs)[1L]]]), call. = FALSE)
  if (any(vapply(resultats, is.null, logical(1)))) stop("Un processus de collecte s’est interrompu.")
  lapply(resultats, "[[", "donnees")
}
