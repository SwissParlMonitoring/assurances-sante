# Les frontières Unicode empêchent les sigles d'être trouvés dans un autre mot.
categories <- jsonlite::fromJSON("keywords.json")
alternatives <- paste(c(
  paste0("(?i:", categories$words, ")"),
  categories$acronyms[nzchar(categories$acronyms)]
), collapse = "|")
pattern_assurances <- stringr::regex(paste0(
  "(?<![\\p{L}\\p{N}])(?:", alternatives, ")(?![\\p{L}\\p{N}])"
))
