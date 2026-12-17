#' @title generate_and_export_all_friskvik_indicators
#' @description
#' Looper over oppsatte friskvikfiler og skriver csv
#' @param parameters global parameters
#' @noRd
generate_and_export_all_friskvik_indicators <- function(parameters) {
  ID <- NULL
  if(!parameters$write) return(invisible(NULL))
  indikatorer <- parameters$friskvik[, .SD, .SDcols = c("INDIKATOR", "ID")]
  if (nrow(indikatorer) == 0){
    khtools::msg("\n** INGEN FRISKVIKFILER SATT OPP")
    return(invisible(NULL))
  }
  
  khtools::msg("* Lager Friskvikfil(er):")
  for(i in seq_len(nrow(indikatorer))){ 
    generate_and_export_friskvik_indicator(id = indikatorer[i, ID], parameters = parameters)
  }
  invisible(NULL)
}


#' @title generate_and_export_friskvik_indicator
#' @description
#' Genererer og skriver hver enkelt friskvikfil 
#' @noRd
generate_and_export_friskvik_indicator <- function(id, parameters){
  ID <- KUBE_NAVN <- NULL
  con <- parameters$duck
  FVdscr <- parameters$friskvik[ID == id]
  if(nrow(FVdscr) != 1) stop("Fant ikke unik FRISKVIK-definisjon for ID = ", id)
  
  if(!FVdscr$MODUS %in% c("K", "F", "B")){
    khtools::msg("\n*** ADVARSEL: modus ", FVdscr$MODUS, " st\u00f8ttes ikke for FRISKVIK")
    return(invisible(NULL))
  }

  # GEO-filter
  geo_filter <- switch(FVdscr$MODUS,
                       "K" = c("K", "F", "L"),
                       "B" = c("B", "K", "F", "L"),
                       "F" = c("F", "L"))
  geovals <- paste(khtools::sql_quote_S(con, geo_filter),collapse = ", ")
  
  where <- sprintf("GEOniv IN (%s)", geovals)
  
  # ALDER-filter
  if(is_not_empty(FVdscr$ALDER) && FVdscr$ALDER != "-"){
    amin <- parameters$fileinformation[[parameters$files$TELLER]]$amin
    amax <- parameters$fileinformation[[parameters$files$TELLER]]$amax
    age_filter <- FVdscr$ALDER
    age_filter <- gsub("^(\\d+)$", "\\1_\\1", age_filter)
    age_filter <- gsub("^(\\d+)_$", paste0("\\1_", amax), age_filter)
    age_filter <- gsub("^_(\\d+)$", paste0(amin, "_\\1"), age_filter)
    age_filter <- gsub("^ALLE$", paste0(amin, "_", amax), age_filter)
    
    where <- c(where, sprintf("ALDER = '%s'", age_filter))
  }
  
  # STANDARD-dimensjon-filter
  for(tab in c("AARh", "KJONN", "INNVKAT", "UTDANN", "LANDBAK")){
    val <- FVdscr[[tab]]
    if(is_not_empty(val) && val != "-"){
      where <- c(where, sprintf("%s = '%s'", tab, val))}
  }
  
  # EKSTRA-dimensjon-filter
  if(is_not_empty(FVdscr$EKSTRA_TAB) && FVdscr$EKSTRA_TAB != "-"){
    where <- c(where, paste0("(",r_filter_to_sql(FVdscr$EKSTRA_TAB),")"))
  }
  
  where_sql <- paste(where, collapse = " AND ")
  
  select_cols <- c(getOption("kh.friskviktabs"), getOption("kh.friskvikvals"))
  available_cols <- DBI::dbListFields(con, "ALLVIS_base")
  
  select_expr <- vapply(select_cols,
    function(x){ 
      x_quote <- as.character(khtools::sql_quote_I(con, x))
      if(x %in% available_cols){ 
        x_quote
      } else if(x %in% getOption("kh.friskviktabs")){
        sprintf("CAST(NULL AS VARCHAR) AS %s", x_quote)
      } else {
        sprintf("CAST(NULL AS DOUBLE) AS %s", x_quote)
      }
      
    },
    character(1)
  )
  
  # if(is_not_empty(FVdscr$ALTERNATIV_MALTALL)){
  #   altcol <- FVdscr$ALTERNATIV_MALTALL
  #   select_expr <- c(
  #     khtools::sql_quote_I(con, getOption("kh.friskviktabs")),
  #     sprintf("%s AS MALTALL", khtools::sql_quote_I(con, altcol)),
  #     sprintf(
  #       "CAST(NULL AS DOUBLE) AS %s",
  #       khtools::sql_quote_I(con,
  #                            setdiff(getOption("kh.friskvikvals"), "MALTALL")))
  #   )
  # }
  
  if(is_not_empty(FVdscr$ALTERNATIV_MALTALL)){
    altcol <- FVdscr$ALTERNATIV_MALTALL
    
    select_expr <- c(
      select_expr[getOption("kh.friskviktabs")],
      sprintf(
        "%s AS MALTALL",
        khtools::sql_quote_I(con, altcol)
      ),
      sprintf(
        "CAST(NULL AS DOUBLE) AS %s",
        khtools::sql_quote_I(
          con,
          setdiff(getOption("kh.friskvikvals"), "MALTALL")
        )
      )
    )
  }
  
  # Sette filsti
  profile <- tolower(FVdscr$PROFILTYPE)
  geolevel <- switch(FVdscr$MODUS,
                     "F" = "fylke",
                     "K" = "kommune",
                     "B" = "bydel")
  friskvik_path <- getOption("kh.paths")$kube$friskvik[[profile]][[geolevel]]
  setPath <- file.path(friskvik_path, parameters$year, "csv")
  
  if(!fs::dir_exists(setPath)) fs::dir_create(setPath)
  filename <- file.path(setPath, paste0(FVdscr$INDIKATOR, "_", parameters$batchdate,".csv"))
  msgpath <- file.path(basename(friskvik_path), parameters$year, "csv", basename(filename))
  
  # Sjekke antall rader
  nrows_sql <- sprintf("SELECT COUNT(*) AS N FROM ALLVIS_base WHERE %s", where_sql)
  nrows <- DBI::dbGetQuery(con, nrows_sql)$N
  if(nrows == 0){
    khtools::msg("\n!!-->> INGEN RADER I FRISKVIKFIL, IKKE GENERERT:", msgpath)
    return(invisible(NULL))
  }
  
  khtools::msg("-", msgpath)
  
  n_expected_rows_sql <- sprintf("SELECT COUNT(*) AS N FROM GeoKoder WHERE TYP = 'O' AND GEOniv IN (%s) AND FRA <= '%s' AND TIL > '%s'",
                                 geovals, parameters$year, parameters$year)
  n_expected <- DBI::dbGetQuery(con, n_expected_rows_sql)$N
  
  if(nrows != n_expected && !grepl("UNGDATA", parameters$name)){
    warning("\nFEIL I FRISKVIKFILTER som gir ", nrows, " / ", n_expected, " forventede rader, er dette riktig eller er det noe feil i friskvikfilteret?")
  }
  
  
  export_sql <- sprintf(
    "COPY (
    SELECT %s FROM ALLVIS_base WHERE %s
    )
    TO '%s'
    (HEADER, DELIMITER ';')",
    paste(select_expr, collapse = ",\n        "),
    where_sql,
    gsub("\\\\", "/", filename, fixed = TRUE)
  )
  
  invisible(DBI::dbExecute(con, export_sql))
  invisible(NULL)
}

#' @title generate_specific_friskvik_indicators
#' @description
#' Lager friskvikfiler fra allerede godkjent kube
#' @param cubename navn
#' @param friskvik_id Kan evt spesifisere FRISVIK_ID. Dersom denne er NULL lages alle
#' @param year friskvikår, default = getOption("khfunctions.profileyear")
#' @export
generate_specific_friskvik_indicators <- function(cubename = NULL, friskvik_id = NULL, year = getOption("khfunctions.profileyear")){
  ID <- KUBE_NAVN <- NULL
  
  if(is.null(cubename)) stop("cubename kan ikke v\u00e6re NULL")
  overwritewarning <- paste(
    "\n** Filer overskrives om de eksisterer",
    "\n** Bare csv-mappen endres, eksisterende godkjentmapper endres IKKE!"
  )
  
  user_args <- list(name = cubename, year = year)
  parameters <- get_cubeparameters(user_args = user_args)
  on.exit({
    khtools::duckdb_shutdown(con = parameters$duck)
    }, add = TRUE)
  khelsa <- khtools::connect_access(getOption("kh.paths")$database$khelsa)
  on.exit(DBI::dbDisconnect(khelsa), add = TRUE)
  
  valid_cube <- read_kubestatus(con = khelsa, year)[KUBE_NAVN == cubename]
  
  if(nrow(valid_cube) == 0){
    khtools::msg("*** Ingen godkjent kube funnet i KUBESTATUS, kan ikke lage friskvikfiler")
    return(invisible(NULL))
  }
  
  if(nrow(valid_cube) > 1){
    khtools::msg("*** > 1 godkjent kube funnet i KUBESTATUS som matchet cubename, kan ikke lage friskvikfiler")
    return(invisible(NULL))
  }
  
  parameters[["batchdate"]] <- valid_cube$DATOTAG_KUBE
  indicators <- parameters$friskvik[, .SD, .SDcols = c("INDIKATOR", "ID")]
  
  if(is.null(friskvik_id)){
    ids <- indicators$ID
    names <- indicators$INDIKATOR
  } else if(any(!friskvik_id %in% indicators$ID)){
    stop("Minst en av \u00f8nskede FRISKVIK-IDer (",
         paste(friskvik_id, collapse = ", "),
         ") finnes ikke i FRISKVIK-tabellen!"
      )
  } else {
    ids <- indicators[ID %in% friskvik_id]$ID
    names <- indicators[ID %in% friskvik_id]$INDIKATOR
  }
 
  khtools::msg("* Lager f\u00f8lgende friskvikfiler, FRISKVIK-ID(er):",
                        paste0("\n- INDIKATOR: ",names, ", ID: ", ids), overwritewarning)
  
  cube_name <- sprintf("%s_%s.parquet", valid_cube$KUBE_NAVN, valid_cube$DATOTAG_KUBE)
  kubepath <- file.path(getOption("kh.paths")$kube$statbank$dat$full, cube_name)
  
  if(!file.exists(kubepath)) stop("Finner ikke godkjent kube ", kubepath, "\nSjekk om datotag i kubestatus er korrekt")
  con <- parameters$duck
  khtools::duckdb_create_new_table(con = con, target = "KUBE",
                                   select_sql = sprintf("SELECT * FROM read_parquet(%s)", 
                                                        khtools::sql_quote_S(con, kubepath)))
  
  # Alltid initialiser outvalues for korrekt skjuling av tall
  parameters[["outvalues"]] <- get_outvalues_allvis(parameters = parameters)
  
  # Kompatibilitetsfiks for kuber som ikke har SPVFLAGG-kolonnen
  if(!"SPVFLAGG" %in% khtools::duckdb_get_columns(con, "KUBE")){
    set_spvflagg(parameters = parameters)
  }
  
  generate_allvis_base(parameters = parameters)
  
  khtools::msg("\n* Skriver filer: ")
  for(i in ids){
    generate_and_export_friskvik_indicator(id = i, parameters = parameters)
  }
  
  invisible(NULL)
}
