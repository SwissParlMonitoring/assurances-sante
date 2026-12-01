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
