# Script pour rechercher les mentions des assurances et de la santé dans les débats parlementaires
# (Bulletin officiel / Amtliches Bulletin)
#
# VERSION 1.0 - Débats parlementaires
# - Recherche dans les transcriptions des débats (table Transcript)
# - Exporte un JSON pour le site web

# Force HTTP/1.1 to avoid curl HTTP/2 framing errors
library(httr)
httr::set_config(httr::config(http_version = 1.1))

packages <- c(
  "dplyr", "swissparl", "stringr", "openxlsx", "jsonlite", "xfun"
)

missing <- packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)]

if (length(missing) > 0) {
  stop(
    "Missing packages: ", paste(missing, collapse = ", "),
    "\nInstall them with install.packages().",
    call. = FALSE
  )
}

invisible(lapply(packages, library, character.only = TRUE))

# ============================================================================
# PARAMÈTRES
# ============================================================================

FICHIER_DEBATS_JSON <- "debates_data.json"
sessions_df <- jsonlite::fromJSON("sessions.json")$sessions
sessions_df$start <- as.Date(sessions_df$start)
sessions_df$end <- as.Date(sessions_df$end)
today <- Sys.Date()

sessions_disponibles <- sessions_df[
  !is.na(sessions_df$code) & nzchar(sessions_df$code) &
    substr(sessions_df$code, 1, 2) %in% c("50", "51", "52") &
    sessions_df$start <= today,
]
historique <- !file.exists(FICHIER_DEBATS_JSON) ||
  length(jsonlite::fromJSON(FICHIER_DEBATS_JSON)$items) == 0
if (historique) {
  SESSIONS_DEBATS <- sessions_disponibles$code
} else {
  SESSIONS_DEBATS <- sessions_disponibles$code[sessions_disponibles$end >= today - 30]
  if (!length(SESSIONS_DEBATS)) SESSIONS_DEBATS <- tail(sessions_disponibles$code, 2)
}
cat("Sessions à scanner:", paste(SESSIONS_DEBATS, collapse = ", "), "\n")

# Fichiers de sortie
FICHIER_DEBATS_EXCEL <- "Debats_Assurances_Sante.xlsx"
FICHIER_NEW_IDS_DEBATS <- "new_ids_debates_tracking.json"
JOURS_NOUVEAUTE <- 4

source("keywords.R")

# ============================================================================
# RECHERCHE DES DÉBATS
# ============================================================================

cat("============================================\n")
cat("RECHERCHE DES DÉBATS PARLEMENTAIRES\n")
cat("============================================\n\n")

rechercher_debats <- function(session_id, langue, motif) {
  cat("  Recherche ", langue, "...", sep = "")
  debats <- tryCatch({
    transcriptions <- get_data(table = "Transcript", Language = langue, IdSession = session_id)
    if (!is.null(transcriptions) && nrow(transcriptions) > 0) {
      transcriptions |>
        filter(!is.na(Text)) |>
        mutate(Text = strip_html(Text)) |>
        filter(str_detect(Text, .env$motif)) |>
        mutate(Langue = .env$langue) |>
        select(
          ID, IdSession, IdSubject, SortOrder, MeetingDate, MeetingCouncilAbbreviation,
          SpeakerFullName, SpeakerFunction, ParlGroupAbbreviation, CantonAbbreviation,
          Text, Langue, Start, End
        )
    }
  }, error = function(e) {
    stop("Session ", session_id, " / ", langue, ": ", conditionMessage(e), call. = FALSE)
  })

  if (is.null(debats) || nrow(debats) == 0) {
    cat(" 0 trouvés\n")
    return(NULL)
  }

  cat(" ", nrow(debats), "trouvés\n")
  debats
}

Debats_Tous <- tibble()

for (session_id in SESSIONS_DEBATS) {
  cat("Session", session_id, ":\n")

  session_debats <- bind_rows(
    rechercher_debats(session_id, "DE", pattern_assurances),
    rechercher_debats(session_id, "FR", pattern_assurances),
    rechercher_debats(session_id, "IT", pattern_assurances)
  )
  Debats_Tous <- bind_rows(Debats_Tous, session_debats)
}

# Dédoublonner par ID
if (!is.null(Debats_Tous) && nrow(Debats_Tous) > 0) {
  Debats_Tous <- Debats_Tous |>
    distinct(ID, .keep_all = TRUE)
}

# En mode CI: fusionner avec les données existantes
if (!historique) {
  cat("Fusion avec les données existantes...\n")
  ancien_json <- jsonlite::fromJSON(FICHIER_DEBATS_JSON)
  
  if (!is.null(ancien_json$items) && length(ancien_json$items) > 0) {
    anciens_debats <- as_tibble(ancien_json$items)
    
    sessions_scannees <- SESSIONS_DEBATS
    anciens_autres_sessions <- anciens_debats |>
      filter(!id_session %in% sessions_scannees)
    
    cat("  -> Débats existants (autres sessions):", nrow(anciens_autres_sessions), "\n")
    cat("  -> Débats scannés (sessions récentes):", nrow(Debats_Tous), "\n")
  }
}

# Récupérer les infos sur les objets parlementaires via SubjectBusiness
cat("Récupération des infos sur les objets parlementaires...\n")
subject_ids <- unique(Debats_Tous[["IdSubject"]])
cat("  ->", length(subject_ids), "sujets uniques à enrichir\n")

SubjectBusiness_All <- NULL
for (sid in subject_ids) {
  sb <- tryCatch({
    result_fr <- get_data(table = "SubjectBusiness", Language = "FR", IdSubject = as.integer(sid))
    title_fr <- if(nrow(result_fr) > 0 && "Title" %in% names(result_fr)) result_fr$Title[1] else NA_character_
    
    result_de <- get_data(table = "SubjectBusiness", Language = "DE", IdSubject = as.integer(sid))
    title_de <- if(nrow(result_de) > 0 && "Title" %in% names(result_de)) result_de$Title[1] else NA_character_
    
    result_it <- get_data(table = "SubjectBusiness", Language = "IT", IdSubject = as.integer(sid))
    title_it <- if(nrow(result_it) > 0 && "Title" %in% names(result_it)) result_it$Title[1] else NA_character_
    
    base_result <- if(nrow(result_fr) > 0) result_fr else result_de
    
    dept <- NA_character_
    if(nrow(base_result) > 0 && !is.na(base_result$BusinessNumber[1])) {
      business_info <- tryCatch({
        get_data(table = "Business", ID = base_result$BusinessNumber[1], Language = "DE")
      }, error = function(e) NULL)
      if(!is.null(business_info) && nrow(business_info) > 0 && "ResponsibleDepartmentAbbreviation" %in% names(business_info)) {
        dept <- business_info$ResponsibleDepartmentAbbreviation[1]
      }
    }
    
    if(nrow(base_result) > 0) {
      tibble(
        IdSubject = base_result$IdSubject[1],
        BusinessNumber = base_result$BusinessNumber[1],
        BusinessShortNumber = base_result$BusinessShortNumber[1],
        TitleFR = title_fr,
        TitleDE = title_de,
        TitleIT = title_it,
        Department = dept
      )
    } else {
      NULL
    }
  }, error = function(e) {
    cat("    Erreur pour sujet", sid, ":", conditionMessage(e), "\n")
    NULL
  })
  if (!is.null(sb)) {
    SubjectBusiness_All <- bind_rows(SubjectBusiness_All, sb)
  }
  Sys.sleep(0.1)
}

cat("  ->", if(!is.null(SubjectBusiness_All)) nrow(SubjectBusiness_All) else 0, "sujets avec infos business\n")

if (!is.null(SubjectBusiness_All) && nrow(SubjectBusiness_All) > 0) {
  SubjectBusiness_All <- SubjectBusiness_All |>
    mutate(IdSubject = as.character(IdSubject))
  
  Debats_Tous <- Debats_Tous |>
    left_join(SubjectBusiness_All, by = "IdSubject")
  cat("  -> Infos objets ajoutées pour", sum(!is.na(Debats_Tous$BusinessShortNumber)), "débats\n")
} else {
  Debats_Tous <- Debats_Tous |>
    mutate(
      BusinessNumber = NA_integer_,
      BusinessShortNumber = NA_character_,
      TitleFR = NA_character_,
      TitleDE = NA_character_,
      TitleIT = NA_character_,
      Department = NA_character_
    )
}

cat("\n")

# ============================================================================
# EXPORT
# ============================================================================

if (!is.null(Debats_Tous) && nrow(Debats_Tous) > 0) {
  
  # Export Excel
  cat("Export Excel...\n")
  Debats_Export <- Debats_Tous |>
    mutate(
      Extrait = str_sub(Text, 1, 500)
    ) |>
    select(ID, MeetingDate, MeetingCouncilAbbreviation, SpeakerFullName, ParlGroupAbbreviation, 
           CantonAbbreviation, Langue, Extrait, Text) |>
    arrange(MeetingDate, MeetingCouncilAbbreviation)
  
  wb_debats <- createWorkbook()
  addWorksheet(wb_debats, "Assurances et Santé")
  writeDataTable(wb_debats, "Assurances et Santé", Debats_Export)
  saveWorkbook(wb_debats, file = FICHIER_DEBATS_EXCEL, overwrite = TRUE)
  cat("  ->", FICHIER_DEBATS_EXCEL, "\n")
  
  # Export JSON
  cat("Export JSON...\n")
  Debats_JSON_Nouveaux <- Debats_Tous |>
    transmute(
      id = ID,
      id_subject = IdSubject,
      id_session = IdSession,
      sort_order = SortOrder,
      date = as.character(MeetingDate),
      council = MeetingCouncilAbbreviation,
      speaker = SpeakerFullName,
      function_speaker = SpeakerFunction,
      party = ParlGroupAbbreviation,
      canton = CantonAbbreviation,
      affair_id = as.character(BusinessNumber),
      business_number = BusinessShortNumber,
      business_title_fr = coalesce(TitleFR, TitleDE),
      business_title_de = coalesce(TitleDE, TitleFR),
      business_title_it = coalesce(TitleIT, TitleFR),
      department = Department,
      text = Text,
      language = Langue
    )
  
  ids_existants <- c()
  Debats_JSON <- Debats_JSON_Nouveaux
  
  if (file.exists(FICHIER_DEBATS_JSON)) {
    ancien_json <- jsonlite::fromJSON(FICHIER_DEBATS_JSON)
    if (!is.null(ancien_json$items) && length(ancien_json$items) > 0) {
      ids_existants <- ancien_json$items$id
      
      if (!historique) {
        anciens_items <- as_tibble(ancien_json$items)
        anciens_autres <- anciens_items |>
          filter(!id_session %in% SESSIONS_DEBATS)
        
        Debats_JSON <- bind_rows(anciens_autres, Debats_JSON_Nouveaux) |>
          distinct(id, .keep_all = TRUE)
        
        cat("  -> Fusion: ", nrow(anciens_autres), " anciens + ", nrow(Debats_JSON_Nouveaux), " scannés = ", nrow(Debats_JSON), " total\n")
      }
    }
  }
  
  nouveaux_ids <- setdiff(Debats_JSON$id, ids_existants)
  cat("  -> Nouveaux débats détectés:", length(nouveaux_ids), "\n")
  
  # Charger le suivi existant des new_ids
  new_ids_tracking <- if (file.exists(FICHIER_NEW_IDS_DEBATS)) {
    jsonlite::fromJSON(FICHIER_NEW_IDS_DEBATS)
  } else {
    list()
  }
  
  if (is.list(new_ids_tracking) && length(new_ids_tracking) > 0) {
    new_ids_df <- tibble(
      id = names(new_ids_tracking),
      date_added = as.Date(unlist(new_ids_tracking))
    )
  } else {
    new_ids_df <- tibble(id = character(0), date_added = as.Date(character(0)))
  }
  
  date_limite_nouveaute <- Sys.Date() - JOURS_NOUVEAUTE
  new_ids_df <- new_ids_df |>
    filter(date_added >= date_limite_nouveaute)
  
  if (length(nouveaux_ids) > 0) {
    for (nid in nouveaux_ids) {
      if (!nid %in% new_ids_df$id) {
        new_ids_df <- bind_rows(new_ids_df, tibble(id = as.character(nid), date_added = Sys.Date()))
      }
    }
  }
  
  new_ids_list <- setNames(as.list(as.character(new_ids_df$date_added)), new_ids_df$id)
  jsonlite::write_json(new_ids_list, FICHIER_NEW_IDS_DEBATS, auto_unbox = TRUE, pretty = TRUE)
  cat("  -> Nouveautés actives:", nrow(new_ids_df), "(", JOURS_NOUVEAUTE, "jours)\n")
  
  vrais_nouveaux_ids <- new_ids_df$id
  
  jsonlite::write_json(
    list(
      meta = list(
        sessions = paste(SESSIONS_DEBATS, collapse = ", "),
        count = nrow(Debats_JSON),
        updated = as.character(Sys.time())
      ),
      new_ids = vrais_nouveaux_ids,
      items = Debats_JSON
    ),
    FICHIER_DEBATS_JSON,
    auto_unbox = TRUE,
    pretty = TRUE
  )
  cat("  ->", FICHIER_DEBATS_JSON, "\n")
  
  # ============================================================================
  # RÉSUMÉ
  # ============================================================================
  
  cat("\n============================================\n")
  cat("RÉSUMÉ\n")
  cat("============================================\n")
  cat("Sessions analysées:", paste(SESSIONS_DEBATS, collapse = ", "), "\n")
  cat("Total débats:", nrow(Debats_Tous), "\n")
  cat("\nPar conseil:\n")
  print(table(Debats_Tous$MeetingCouncilAbbreviation))
  cat("\nPar groupe:\n")
  print(table(Debats_Tous$ParlGroupAbbreviation))
  cat("\nFichiers exportés:\n")
  cat(" -", FICHIER_DEBATS_EXCEL, "\n")
  cat(" -", FICHIER_DEBATS_JSON, "\n")
  cat("\n⚠️  N'oubliez pas de commit/push sur GitHub!\n")
  
} else {
  cat("Aucun nouveau débat trouvé pour les sessions scannées.\n")
  
  if (!historique) {
    cat("Mise à jour de meta.updated...\n")
    ancien_json <- jsonlite::fromJSON(FICHIER_DEBATS_JSON, simplifyVector = FALSE)
    ancien_json$meta$sessions <- paste(SESSIONS_DEBATS, collapse = ", ")
    ancien_json$meta$updated <- as.character(Sys.time())
    jsonlite::write_json(ancien_json, FICHIER_DEBATS_JSON, auto_unbox = TRUE, pretty = TRUE)
    cat("  -> meta.updated mis à jour dans", FICHIER_DEBATS_JSON, "\n")
  }
}
