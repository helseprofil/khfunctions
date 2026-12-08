#' @title read_original_file
#' @description
#' Reads the original file, with specific methods to read XLS/XLSX/CSV/SPSS-files, 
#' all producing data.table for further processing. Excel/CSV-files are further formatted
#' according to parameters set inn INNLESARGS (or default values). 
#' @param filedescription Row from parameters$read_parameters corresponding to the current file
#' @param parameters filegroup parameters, set by `get_filegroup_parameters()`
#' @returns original file is read into duckdb as `temp_orgfile`
read_original_file <- function(filedescription, parameters){
  read_arg_list <- format_innlesarg_as_list(filedescription$INNLESARG)
  con <- parameters$duck
  outtable <- "temp_orgfile"
  
  original_filepath <- filedescription$filepath
  if(!file.exists(original_filepath)) stop("Finner ikke fil: ", original_filepath)
  
  # Kopiere lokalt for raskere lesing dersom localread = TRUE
  # Overstyres for ungdatafiler dersom @ungdata er satt i INNLESARG::pqcols
  localread <- isTRUE(parameters$localread)
  if (localread && !is.null(read_arg_list$pqcols)) {
    pqcols <- trimws(strsplit(read_arg_list$pqcols, "|", fixed = TRUE)[[1L]])
    if ("@ungdata" %in% pqcols) localread <- FALSE
  }
  
  if(localread){
    khtools::msg("- Fors\u00f8ker \u00e5 bruke lokal kopi av kildefilen (raskest)")
    tmp_filepath <- tempfile(fileext = paste0(".", tools::file_ext(original_filepath)))
    on.exit(unlink(tmp_filepath, force = TRUE), add = TRUE)
    copied <- isTRUE(suppressWarnings(file.copy(from = original_filepath, to = tmp_filepath, overwrite = TRUE)))
    if(!copied){
      khtools::msg("- Kunne ikke kopiere til lokal tempfil, leser fra nettverksdisk")
    } else {
      md5 <- tools::md5sum(c(original_filepath, tmp_filepath))
      copyidentical <- !anyNA(md5) && identical(unname(md5[[1L]]), unname(md5[[2L]]))
      if(!copyidentical){
        khtools::msg("- Lokal kopi av originalfilen er ikke identisk med kildefilen, leser fra nettverksdisk")
      } else {
        filedescription$filepath <- tmp_filepath
      }
    }
  }
  
  switch(toupper(filedescription$FORMAT),
         "PARQUET" = do_read_org_parquet(filedescription = filedescription, read_arg_list = read_arg_list, con = con, outtable = outtable),
         "XLS" = do_read_org_excel(filedescription = filedescription, read_arg_list = read_arg_list, con = con, outtable = outtable),
         "XLSX" = do_read_org_excel(filedescription = filedescription, read_arg_list = read_arg_list, con = con, outtable = outtable),
         "CSV" = do_read_org_csv(filedescription = filedescription, read_arg_list = read_arg_list, con = con, outtable = outtable),
         "SPSS" = do_read_org_spss(filedescription = filedescription, con = con, outtable = outtable))
  
  invisible(DBI::dbExecute(con, sprintf("ALTER TABLE %s DROP COLUMN IF EXISTS LEVEL", outtable)))
  convert_duckdb_cols_to_string(con = con, tablename = "temp_orgfile")
  khtools::msg("- Originalfil lest inn og alle kolonner konvertert til string")
  invisible(NULL)
}

#' @title format_innlesarg_as_list
#' @description
#' Splitter args ved komma, beholder uttrykk i hermetegn eller c()
#' @param args INNLESARG
#' @returns a list of argument name-value pairs, or empty list if no INNLESARG provided
format_innlesarg_as_list <- function(args){
  if(is_empty(args)) return(list())
  splitargs <- unlist(regmatches(args, gregexpr('(\\w+=(?:\"[^\"]*\"|c\\([^\\)]*\\)|[^,]+)|[^,]+)(,|$)', args, perl = TRUE)))
  splitargs <- gsub(",$", "", splitargs)
  valid_args <- grepl("^\\w+=.+", splitargs)
  if (!all(valid_args)) {
    invalid_args <- splitargs[!valid_args]
    stop(paste("Feil i INNLESARG: argumenter uten verdi funnet:", paste(invalid_args, collapse = ", ")))
  }
  arglist <- lapply(splitargs, function(x){
    x <- strsplit(x, "=")[[1]]
    name = trimws(x[1])
    value = trimws(x[2])
    if(grepl("^\"", value) && grepl("\"$", value)) value <- gsub("^\"|\"$", "", value)
    if(grepl("TRUE|FALSE", value)) value <- as.logical(value)
    if(!is.logical(value) && !is.na(suppressWarnings(as.numeric(value)))) value <- as.numeric(value)
    if (grepl("^c\\(", value) && grepl("\\)$", value)) {
      value <- gsub("^c\\(|\\)$", "", value)
      value <- as.numeric(strsplit(value, ",")[[1]])
    }
    return(setNames(list(value), name))
  })
  arglist <- unlist(arglist, recursive = F)
  return(arglist)
}

#' @title do_read_org_parquet
#' @description
#' Reads .parquet files. As orgfiles must be read as character only, read_parquet cannot be used here.
#' @keywords internal
#' @noRd
do_read_org_parquet <- function(filedescription, read_arg_list, con, outtable){
  path <- normalizePath(filedescription$filepath, winslash = "/")
  khtools::duckdb_drop_tables(con, outtable)
  
  pqcols <- read_arg_list$pqcols
  
  if(is.null(pqcols)) {
    cols_sql <- "*"
  } else {
    pqcols <- trimws(strsplit(pqcols, "|", fixed = TRUE)[[1L]])
    
    if (!length(pqcols) || anyNA(pqcols) || any(!nzchar(pqcols))) {
      stop("Ugyldig pqcols i INNLESARG.", call. = FALSE)
    }
    
    # Hent faktiske kolonnenavn fra Parquet-filen
    schema <- DBI::dbGetQuery(con, sprintf("DESCRIBE SELECT * FROM read_parquet(%s)",
                                           khtools::sql_quote_S(con, path)))
    available_cols <- schema[["column_name"]]
    if (anyDuplicated(tolower(available_cols))) {
      stop("Parquet-filen inneholder kolonnenavn som bare skiller seg i store/sm\u00e5 bokstaver.", call. = FALSE)
    }
    # Utvid referansen til felles Ungdata-kolonner
    use_ungdatakols <- "@ungdata" %in% pqcols
    explicit_cols <- setdiff(pqcols, "@ungdata")
    default_cols <- character()
    if(use_ungdatakols) {
      default_cols <- getOption("khfunctions.ungdata_default")
      if(is.null(default_cols)) {
        stop("Option 'khfunctions.ungdata_default' mangler.", call. = FALSE)
      }
      # Manglende defaultkolonner ignoreres
      # Eksisterende kolonner matches case-insensitivt
      default_cols <- available_cols[tolower(available_cols) %in% tolower(default_cols)]
    }
    
    # Eksplisitte kolonner som ikke finnes
    missing_cols <- explicit_cols[!tolower(explicit_cols) %in% tolower(available_cols)]
    
    if(length(missing_cols)) {
      warning("F\u00f8lgende INNLESARG-pqcols finnes ikke i originalfilen: ",
              paste(missing_cols, collapse = ", "), call. = FALSE)
    }
    
    # Eksisterende eksplisitte kolonner, med faktiske navn fra filen
    explicit_cols <- available_cols[tolower(available_cols) %in% tolower(explicit_cols)]
    
    # Behold bare eksisterende kolonner
    pqcols <- unique(c(default_cols, explicit_cols))
    
    if(!length(pqcols)) {
      stop("Ingen av kolonnene angitt i pqcols finnes i originalfilen.", call. = FALSE)
    }
    
    cols_sql <- paste(khtools::sql_quote_I(con, pqcols), collapse = ", ")
  }
  
  sql <- sprintf("SELECT %s FROM read_parquet(%s)", 
                 cols_sql, 
                 khtools::sql_quote_S(con, path))
  tryCatch(
    khtools::duckdb_create_new_table(con, target = outtable, select_sql = sql),
    error = function(e) {
      stop( "Error when reading file: ", filedescription$FILNAVN, "\n", conditionMessage(e))
    }
  )
  invisible(NULL)
}

#' @noRd
do_read_org_spss <- function(filedescription, con, outtable){
  khtools::duckdb_drop_tables(con, outtable)
  file <-try(foreign::read.spss(file = filedescription$filepath, use.value.labels = FALSE, max.value.labels = 0, as.data.frame = T), silent = T)
  if(inherits(file, "try-error")) stop("Error when reading file: ", filedescription$FILNAVN)
  data.table::setDT(file)
  repair_colnames(file)
  khtools::duckdb_write_table(con = con, tablename = outtable, data = file)
  invisible(gc())
}

#' @noRd
do_read_org_csv <- function(filedescription, read_arg_list, con, outtable){
  khtools::duckdb_drop_tables(con, outtable)
  if(is_not_empty(read_arg_list$encoding) && read_arg_list$encoding == "latin1") read_arg_list$encoding <- "Latin-1"
  sep <- ifelse("sep" %in% names(read_arg_list), read_arg_list$sep, ";")
  encoding <- ifelse("encoding" %in% names(read_arg_list), read_arg_list$encoding, "unknown")
  file <- try(data.table::fread(file = filedescription$filepath, header = FALSE, skip = 0, colClasses = "character", sep = sep, encoding = encoding))
  if(inherits(file, "try-error")) stop("Error when reading file: ", filedescription$FILNAVN)
  format_arg_list <- c(list(file = file, filedescription = filedescription), read_arg_list)
  file <- do.call(format_excel_and_csv_files, format_arg_list)
  
  if(any(sapply(file, has_invalid_encoding))){
    file <- try_fix_invalid_utf8(dt = file)
  }
  
  repair_colnames(file)
  khtools::duckdb_write_table(con = con, tablename = outtable, data = file)
  invisible(gc())
}

has_invalid_encoding <- function(x) {
  x <- x[!is.na(x)]
  any(vapply(
    x,
    function(s) is.na(iconv(s, from = "", to = "UTF-8")),
    logical(1)
  ))
}

#' @title try_fix_invalid_utf8
#' @description
#' Tries to fix encoding for columns that cannot be interpreted as UTF-8
#' @noRd
try_fix_invalid_utf8 <- function(dt){
  khtools::msg("\nFors\u00f8ker \u00e5 fikse encodingproblemer. Du b\u00f8r kanskje legge til encoding=\"Latin-1\" i INNLESARG for \u00e5 unng\u00e5 dette i fremtiden.")
  bad_cols <- names(dt)[sapply(dt, has_invalid_encoding)]
  if(length(bad_cols) == 0) return(invisible(dt))
  
  try_encodings <- c("latin1","CP1252","ISO-8859-1")
  
  for (enc in try_encodings) {
    d <- data.table::copy(dt)
    d[, (bad_cols) := lapply(.SD,iconv,from = enc,to = "UTF-8"), .SDcols = bad_cols]
    
    still_bad <- names(d)[sapply(d, has_invalid_encoding)]
    
    if (length(still_bad) == 0) return(invisible(d))
  }
  
  stop(
    "Fant ugyldig UTF-8, men klarte ikke \u00e5 reparere dataene. Du m\u00e5 kanskje legge til encoding=\"Latin-1\" i INNLESARG",
    "Kolonner med problemer: ",
    paste(bad_cols, collapse = ", ")
  )
  
}

#' @noRd
do_read_org_excel <- function(filedescription, read_arg_list, con, outtable){
  khtools::duckdb_drop_tables(con, outtable)
  sheets <- gsub("\'|\\$", "", readxl::excel_sheets(filedescription$filepath))
  sheet <- sheets[1]
  if(is_not_empty(read_arg_list$ark)){
    sheet <- find_correct_excel_sheet(sheet = as.character(read_arg_list$ark), sheets = sheets, filename = filedescription$FILNAVN)
  }
  file <- suppressMessages(try(readxl::read_excel(filedescription$filepath, sheet = sheet, col_names = FALSE, col_types = "text", skip = 0, na = "NA")))
  if(inherits(file, "try-error")) stop("Error when reading file: ", filedescription$FILNAVN)
  data.table::setDT(file)
  file <- do.call(format_excel_and_csv_files, c(list(file = file, filedescription = filedescription), read_arg_list))
  repair_colnames(file)
  khtools::duckdb_write_table(con = con, tablename = outtable, data = file)
  invisible(gc())
}


#' @noRd
find_correct_excel_sheet <- function(sheet, sheets, filename){
  if(sheet %in% sheets) return(sheet)
  candidate <- sheets[grepl(sheet, sheets, ignore.case = TRUE)]
  if(length(candidate) == 1) return(candidate)
  if(length(candidate) > 1) stop("Feil i lesing av fil: ", filename, "\nArknavn '", sheet, "' passer med flere av (", paste(sheets, collapse = ","), ")", sep = "")
  if(length(candidate) == 0) stop("Feil i lesing av fil: ", filename, "\nArknavn '", sheet, "' finnes ikke!", sep = "")
}

#' @title format_excel_and_csv_files
#' @description
#' Formats excel and csv file further according to INNLESING::INNLESARG
#' @noRd
format_excel_and_csv_files <- function(file, filedescription, ...){
  read_arg_list <- list(...)
  default_args <- list(slettRader = numeric(),
                       skip = 0,
                       sisteRad = numeric(), 
                       header = TRUE, 
                       TomRadSlutt = FALSE, 
                       FjernTommeRader = FALSE, 
                       FjernTommeKol = TRUE)
  args <- modifyList(default_args, read_arg_list)
  
  data.table::setnames(file, names(file), excelcols()[1:ncol(file)])
  if(is_not_empty(filedescription$UNDERTABLOK)) file <- handle_undertablok(file = file, filedescription = filedescription)
  if(length(args$slettRader) > 0) file <- file[-args$slettRader]
  if(args$skip > 0) file <- file[-(1:args$skip)]
  if(length(args$sisteRad) > 0) file <- file[1:(args$sisteRad - args$skip - length(args$slettRader))]
  empty_rows <- file[rowSums(is.na(file[, .SD]) | file[, .SD] == "") == ncol(file), which = TRUE]
  if(args$TomRadSlutt && length(empty_rows) > 0) file <- file[1:empty_rows[1]-1]
  if(args$FjernTommeRader && length(empty_rows) > 0) file <- file[-empty_rows]
  empty_cols <- names(file)[sapply(file, function(col) all(is.na(col) | col == ""))]
  if(args$FjernTommeKol){
    file <- file[, .SD, .SDcols = setdiff(names(file), empty_cols)]
    data.table::setnames(file, names(file), excelcols()[1:ncol(file)])
  }
  
  if(is_not_empty(filedescription$MULTIHEAD)){
    file <- handle_multihead(file = file, args = args, filedescription = filedescription)
  } else if(args$header){
    file <- set_file_header_from_firstrow(file = file, filedescription = filedescription)
  }
  if(is_not_empty(filedescription$UNDERTABLOK)) {
    data.table::setnames(file, old = ncol(file), new = gsub("^(.*?):.*", "\\1", filedescription$UNDERTABLOK))
  }
  data.table::setnames(file, names(file), trimws(names(file)))
  return(file)
}

#' @noRd
set_file_header_from_firstrow <- function(file, filedescription){
  if(nrow(file) <= 1) stop("header = TRUE er default, men filen har bare en rad. Skal header = FALSE i INNLESARG eller er det noe annet galt med filen?\n",
                           filedescription$FILNAVN)
  firstrow <- as.character(file[1, .SD])
  nonempty <- which(firstrow != "")
  data.table::setnames(file, old = nonempty, new = firstrow[nonempty]) 
  file <- file[-1]
  return(file)
}

# HELPERS ----


#' @title excelcols
#' @return default excel headers
excelcols <- function(){
  single <- LETTERS
  double <- sapply(single, paste0, single)
  triple <- sapply(double, paste0, single)
  c(single, double, triple)
}

#' @keywords internal
#' @noRd
repair_colnames <- function(dt){
  cols <- trimws(names(dt))
  empty <- cols == ""
  if(any(empty)){
    cols[empty] <- paste0("C", which(empty))
    data.table::setnames(dt, cols)
  }
  invisible(NULL)
}

# TO BE DELETED ----
#' @noRd
#' @description
#' trengs sannsynligvis ikke
handle_multihead <- function(file, args, filedescription){
  # Bruk av flernivaa header. Ikke saerlig elegant syntaks, men prinsippet er rett fram
  # Disse pastes (evt) sammen til en header. Etter reshape splittes kolonneraden (som naa har blitt en kolonne)
  # i sine respektive kolonner. Kan ogsaa vaere pastet sammen originalt
  # Syntaks gir radnummer for de ulike leddene i multihead "c(TABNAVN1=rad1,TABNAVN2=rad2,...)
  # Prossesser parameterstreng for multihead, gir liste med relevante deler
  mhl <- LesMultiHead(filedescription$MULTIHEAD)
  # Juster radnummerering for skip
  mhl$rader <- mhl$rader - args$skip
  headers <- file[mhl$rader]
  headers[headers == ""] <- NA
  # Fyll inn ved "sparse" utfylling, slik som ved "innrykket" tabulering i kolonner
  headers <- zoo::na.locf(t(headers), na.rm = FALSE)
  headstr <- apply(headers, 1, paste, collapse = mhl$sep)
  # Sett nye kolonnenavn for de som dekkes av headstr, resten beholder sine standard ("excel") genererte navn
  nonempty <- as.vector(which(headstr != ""))
  names(file)[nonempty] <- headstr[nonempty]
  file <- file[-(1:length(mhl$rader))] # Dropp linjer brukt til header
  return(file)
}

#' LesMultiHead (kb)
#' @param mhstr multihead string
LesMultiHead <- function(mhstr) {
  mh <- NULL
  # Leser parameterstreng for multihead og gjoer om til relevante variable
  # Velger aa kalle paa denne funksjonen ved behov for samme inputstreng heller enn aa porssessere strengen en gang og sende bitene rundt
  # Finn evt angitt separator (trengs bare settes dersom det er snakk om en originalt pastet rad med annen seaprator enn "|"
  
  if (grepl("sep=\".\"", mhstr)) {
    sep <- sub(".*,sep=\"(.)\"", "\\1", mhstr)
    mhstr <- sub("(.*),sep=\".\"", "\\1", mhstr)
  } else {
    sep <- "&"
  }
  # Les inn rader som inneholder deler
  eval(parse(text = paste("mh<-c(", mhstr, ")")))
  colnames <- names(mh)
  # Sett paste av tabnavn. Denne blir senere splitta til kolonnenavn
  varname <- paste(names(mh), collapse = "_")
  # Fjern rader som er duplikater, dvs som allerede er pastet sammen originalt
  rader <- mh[!duplicated(mh)]
  return(list(rader = rader, sep = sep, colnames = colnames, varname = varname))
}

#' @noRd
handle_undertablok <- function(file, filedescription){
  # test med filgruppe UFORE, som er eneste som bruker denne
  utl <- unlist(stringr::str_split(filedescription$UNDERTABLOK, ":"))
  loks <- as.numeric(unlist(stringr::str_split(utl[3], ",")))
  offsets <- as.numeric(unlist(stringr::str_split(utl[4], ",")))
  nytab <- character(nrow(file))
  nytab[loks + offsets] <- file[loks, as.numeric(utl[2])]
  nytab[nytab == ""] <- NA
  nytab <- zoo::na.locf(nytab, na.rm = FALSE)
  file[, nytab := nytab]
  return(file)
}
