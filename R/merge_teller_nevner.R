#' @title merge_teller_nevner
#' @description
#' Merge TELLER/NEVNER files, create initial KUBE and update the empty data.table by reference. 
#' Return the initial design, to be used later. 
#' 
#' @param parameters parameters generated with get_cubeparameters()
#' @param standardfiles Should standard teller and nevner files be used? default = FALSE
#' @param design Design list
merge_teller_nevner <- function(parameters, standardfiles = FALSE, design = NULL){
  if(standardfiles){
    tellerfile <- "STANDARDTELLER"
    nevnerfile <- "STANDARDNEVNER"
  } else {
    tellerfile <- "TELLER"
    nevnerfile <- "NEVNER"
  }
  tellerfilnavn <- parameters$files[[tellerfile]]
  tellerfildesign <- parameters$filedesign[[tellerfilnavn]]
  isnevnerfil <- is_not_empty(parameters$files[[nevnerfile]])
  nevnerfildesign <- NULL
  if(isnevnerfil) {
    nevnerfilnavn <- parameters$files[[nevnerfile]]
    nevnerfildesign <- parameters$filedesign[[nevnerfilnavn]]
  }
  InitDesign <- get_initialdesign(design = design, tellerfildesign = tellerfildesign, nevnerfildesign = nevnerfildesign, parameters = parameters)
  
  if(!standardfiles){
    KUBEdesign <- FinnKubeDesignB(InitDesign = InitDesign, filename = tellerfilnavn, parameters = parameters)
    TNdesign <- list(Part = KUBEdesign$TMP)
  } else {
    KUBEdesign <- list()
    TNdesign <- InitDesign
  }
  
  con <- parameters$duck
  
  tablename_teller <- ifelse(standardfiles, "STANDARD_TELLER", "TELLER")
  khtools::msg("* Lager", tablename_teller, "fra", tellerfilnavn)
  do_redesign_table_duckdb(con = con, newtable = tablename_teller, orgtable = tellerfilnavn,
                          filedesign = tellerfildesign, targetdesign = TNdesign, parameters = parameters)
  
  if(isnevnerfil) {
    tablename_nevner <- ifelse(standardfiles, "STANDARD_NEVNER", "NEVNER")
    khtools::msg("\n* Lager", tablename_nevner, "fra", nevnerfilnavn)
    do_redesign_table_duckdb(con = con, newtable = tablename_nevner, orgtable = nevnerfilnavn,
                            filedesign = nevnerfildesign, targetdesign = TNdesign, parameters = parameters)
  }
  
  implicitnull_defs <- parameters$fileinformation[[tellerfilnavn]]$vals
  if(isnevnerfil) implicitnull_defs <- c(implicitnull_defs, parameters$fileinformation[[nevnerfilnavn]]$vals)
  
  tntype <- ifelse(standardfiles, "STANDARD_KUBE", "KUBE")
  
  if(length(KUBEdesign) > 0) {
    khtools::msg("\n* Rektangulariserer")
    set_rectangularized_cube_design(colnames = khtools::duckdb_get_columns(con, tablename_teller), 
                                    design = KUBEdesign$TMP, parameters = parameters, tnfname = tntype)
    report_removed_codes(orgtable = tablename_teller, recttable = tntype, parameters = parameters)
    khtools::duckdb_merge_tables(con = con, mergeto = tntype, mergefrom = tablename_teller,
                                 join_cols = get_duckdb_join_cols(con, tntype, tablename_teller))
    if(isnevnerfil){
      khtools::duckdb_merge_tables(con = con, mergeto = tntype, mergefrom = tablename_nevner,
                                   join_cols = get_duckdb_join_cols(con, tntype, tablename_nevner))
    }
    set_implicit_null_after_merge_duckdb(table = tntype, implicitnull_defs = implicitnull_defs, con = con)
    khtools::msg("\n* Ferdig rektangularisert og merget", tntype)
  } else if (isnevnerfil) {
    khtools::duckdb_merge_tables(con = con, mergeto = tablename_teller, mergefrom = tablename_nevner, result = tntype,
                                 join_cols = get_duckdb_join_cols(con, tablename_teller, tablename_nevner))
    set_implicit_null_after_merge_duckdb(table = tntype, implicitnull_defs = implicitnull_defs, con = con)
    khtools::msg("\n* Ferdig merget", tntype)
  } else {
    khtools::duckdb_drop_tables(con, tntype)
    invisible(DBI::dbExecute(con, paste0("CREATE TABLE ", tntype, " AS SELECT * FROM ", tablename_teller)))
    khtools::msg("\n* Ferdig merget", tntype, ". Har ikke nevnerfil, s\u00e5", tntype, " = tellerfil")
  }
  
  do_filter_invalid_geo_alder_kjonn(con = con, tablename = tntype)
  
  isNYEKOL_RAD <- is_not_empty(parameters$TNPinformation$NYEKOL_RAD)
  isNYEKOL_KOL <- is_not_empty(parameters$TNPinformation$NYEKOL_KOL)
  if(isNYEKOL_RAD || isNYEKOL_KOL){
    dt <- khtools::duckdb_fetch_table(con = con, tablename = tntype)
    if(isNYEKOL_RAD) compute_new_value_from_row_sum(dt = dt, formulas = parameters$TNPinformation$NYEKOL_RAD, fileinfo = parameters$fileinformation[[tellerfilnavn]], parameters = parameters)
    if(isNYEKOL_KOL) compute_new_value_from_formula(dt = dt, formulas = parameters$TNPinformation$NYEKOL_KOL, post_moving_average = FALSE)
    khtools::duckdb_write_and_replace_table_from_R(con = con, tablename = tntype, data = dt)
  }
  
  do_filter_dimensions_duckdb(con = con, tablename = tntype, filters = KUBEdesign$MAIN, parameters = parameters)
  set_teller_nevner_names(con = con, tablename = tntype, TNPparameters = parameters$TNPinformation)
  do_balance_missing_teller_nevner(con = con, tablename = tntype)
  khtools::duckdb_clean(con = parameters$duck)
  if(!standardfiles) parameters[["CUBEdesign"]] <- KUBEdesign$MAIN
  return(invisible(parameters))
}

#' @title do_filter_invalid_geo_alder_kjonn
#' @description remove GEO codes not listed in ACCESS:GEOkoder, as well as invalid KJONN AND ALDER
#' @keywords internal
#' @noRd
do_filter_invalid_geo_alder_kjonn <- function(con, tablename){
  cols <- khtools::duckdb_get_columns(con, tablename)
  
  where <- c("EXISTS (SELECT 1 FROM GEOkoder g WHERE g.GEO = t.GEO AND g.TYP = 'O' AND g.TIL = 9999)")
  vars <- "GEO"
  if ("ALDERl" %in% cols) {
    illegal <- strsplit(getOption("khfunctions.alder_illegal"), "_", fixed = T)[[1]][1]
    ukjent <- strsplit(getOption("khfunctions.alder_ukjent"), "_", fixed = T)[[1]][1]
    verdier <- paste(khtools::sql_quote_S(con, c(illegal, ukjent)), collapse = ", ")
    where <- c(where, sprintf("CAST(t.ALDERl AS VARCHAR) NOT IN (%s)", verdier))
  }
  
  if ("KJONN" %in% cols){
    verdier <- paste(khtools::sql_quote_S(con, c(getOption("khfunctions.illegal"), getOption("khfunctions.ukjent"))), collapse = ", ")
    where <- c(where, sprintf("CAST(t.KJONN AS VARCHAR) NOT IN (%s)", verdier))
  }
  
  where_sql <- paste(where, collapse = "\n AND ")
  sql_feil <- sprintf("SELECT COUNT(*) AS n FROM %s t WHERE NOT (%s)", khtools::sql_quote_I(con, tablename), where_sql)
  n_fjernes <- DBI::dbGetQuery(con, sql_feil)$n
  if(n_fjernes > 0){
    khtools::msg("- Fjerner", n_fjernes, "rader med ugyldig GEO, ALDER eller KJONN")
    sql <- sprintf("SELECT t.* FROM %s t WHERE %s",
                   khtools::sql_quote_I(con, tablename), where_sql)
    khtools::duckdb_replace_existing_table(con = con, target = tablename, select_sql = sql)
  }
  invisible(NULL)
}


#' @title get_initialdesign
#' @noRd
get_initialdesign <- function(design, tellerfildesign, nevnerfildesign, parameters){
  
  if(!is.null(design)) return(design)
  if(is.null(nevnerfildesign)) return(tellerfildesign)
  
  fellesdesign <- FinnFellesTab(DF1 = tellerfildesign, DF2 = nevnerfildesign, parameters = parameters)
  for(del in setdiff(names(tellerfildesign$Part), names(nevnerfildesign$Part))) {
    fellesdesign$Part[[del]] <- tellerfildesign$Part[[del]]
  }
  #Potensielt unødvendig, er det noen gang
  for(del in setdiff(names(nevnerfildesign$Part), names(tellerfildesign$Part))) {
    fellesdesign$Part[[del]] <- nevnerfildesign$Part[[del]]
  }
  return(fellesdesign)
}

#' FinnFellesTab (kb)
#' @param DF1 Første fildesign.
#' @param DF2 Andre fildesign.
#' @param parameters Globale kubeparametre.
FinnFellesTab <- function(DF1, DF2, parameters) {
  # khtools::msg("- Finner fellestab for", DF1, "og", DF2)
  FTabs <- list()
  for (del in intersect(names(DF1$Part), names(DF2$Part))) {
    FTabs[[del]] <- unique(rbind(DF1$Part[[del]], DF2$Part[[del]]))
  }
  RD1 <- find_redesign(orgdesign = DF1, targetdesign = list(Part = FTabs), parameters = parameters)$FULL
  RD2 <- find_redesign(orgdesign = DF2, targetdesign = list(Part = FTabs), parameters = parameters)$FULL
  omktabs <- grep("_omk$", names(RD1), value = T)
  Dekk <- collapse::join(unique(RD1[, .SD, .SDcols = omktabs]), 
                         unique(RD2[, .SD, .SDcols = omktabs]), 
                         how = "i", on = omktabs, overid = 2, verbose = 0)
  rm(RD1, RD2)
  gc()
  data.table::setnames(Dekk, old = names(Dekk), new = gsub("_omk$", "", names(Dekk)))
  FDes <- find_filedesign(Dekk, parameters = parameters)
  return(FDes)
}

#' FinnKubeDesignB (kb)
#'
#' @param parameters global parameters
#' @keywords internal
#' @noRd
FinnKubeDesignB <- function(InitDesign, filename, parameters) {
  KubeD <- list(
    TMP = FinnKubeDesign(KUBEdscr = parameters$CUBEinformation, ORGd = InitDesign, bruk0 = TRUE, FGP = parameters$fileinformation[[filename]], parameters = parameters),
    MAIN = FinnKubeDesign(KUBEdscr = parameters$CUBEinformation, ORGd = InitDesign, bruk0 = FALSE, FGP = parameters$fileinformation[[filename]], parameters = parameters)
  )
  return(KubeD)
}

#' FinnKubeDesign (kb)
#'
#' @param bruk0 finn design med _0-kolonnene, brukes  
#' @param parameters global parameters
#' @keywords internal
#' @noRd
FinnKubeDesign <- function(KUBEdscr, ORGd, bruk0 = TRUE, FGP = list(amin = 0, amax = 120), parameters) {
  Deler <- list()
  for (del in names(parameters$DefDesign$DelKolN)) {
    if (del %in% names(ORGd$Part)) {
      orgd_part <- data.table::copy(ORGd$Part)[[del]][, .SD,.SDcols = setdiff(names(ORGd$Part[[del]]), paste0(del, "_HAR"))]
      koldel <- parameters$DefDesign$DelKolN[del]
      koldel0 <- paste0(koldel, "_0")
      iskoldel0 <- !is.null(KUBEdscr[[koldel0]]) && !is.na(KUBEdscr[[koldel0]]) && KUBEdscr[[koldel0]] != ""
      
      if(bruk0 == TRUE && iskoldel0) {
        delListStr <- KUBEdscr[[koldel0]]
      } else {
        delListStr <- KUBEdscr[[koldel]]
      }
      if(is_not_empty(delListStr)) {
        minus <- grepl("^-\\[", delListStr)
        delListStr <- gsub("^-\\[(.*)\\]$", "\\1", delListStr)
        delListA <- unlist(stringr::str_split(delListStr, ","))
        if (parameters$DefDesign$DelType[del] == "INT") {
          if (del == "A") {
            delListA <- gsub("ALLE", paste0(FGP$amin, "_", FGP$amax), delListA)
            delListA <- gsub("^_(\\d+)", paste0(FGP$amin, "_\\1"), delListA)
            delListA <- gsub("(\\d+)_$", paste0("\\1_", FGP$amax), delListA)
          }
          delListA <- gsub("^(\\d+)$", "\\1_\\1", delListA)
          delListA <- data.table::as.data.table(matrix(as.integer(stringr::str_split_fixed(delListA, "_", 2)), ncol = 2))
        } else if (parameters$DefDesign$DelFormat[del] == "integer") {
          delListA <- as.integer(delListA)
        } else if (parameters$DefDesign$DelFormat[del] == "numeric") {
          delListA <- as.numeric(delListA)
        }
        listDT <- data.table::setnames(data.table::as.data.table(delListA), parameters$DefDesign$DelKols[[del]])
        if (minus == TRUE) {
          Deler[[del]] <- orgd_part[!listDT]
        } else {
          Deler[[del]] <- listDT
        }
      } else if (parameters$DefDesign$DelType[del] == "INT") {
        delN <- parameters$DefDesign$DelKolN[del]
        start <- KUBEdscr[[paste0(delN, "_START")]]
        stopp <- KUBEdscr[[paste0(delN, "_STOP")]]
        if (!(is.null(start) | is.null(stopp))) {
          if(start > stopp) stop(paste0("Kan ikke ha ACCESS::KUBER::", delN, "start (", start, ") > ", delN, "stopp (", stopp, ")"))
          delL <- paste0(delN, "l")
          delH <- paste0(delN, "h")
          DT <- orgd_part
          Deler[[del]] <- DT[DT[[delL]] >= start & DT[[delH]] <= stopp, .SD, .SDcols = c(delL, delH)]
        } else {
          Deler[[del]] <- orgd_part
        }
      } else {
        Deler[[del]] <- ORGd$Part[[del]][, .SD, .SDcols = koldel]
      }
    } 
  }
  return(Deler)
}

#' @title do_redesign_table_duckdb
#' @description
#' Tar originalfilgruppene som er lest inn, og bruker ønsket design til å filtrere og kode om verdier for videre bruk
#' Skriver ferdig redesignet til ny tabell, beholder originaltabellen slik at denne kan være
#' @noRd
do_redesign_table_duckdb <- function(con, newtable, orgtable, filedesign, targetdesign, parameters){
  khtools::duckdb_drop_tables(con, newtable)
  khtools::duckdb_create_new_table(con, 
                                   target = newtable, 
                                   select_sql = sprintf("SELECT * FROM %s", 
                                                        khtools::sql_quote_I(con, orgtable)))
  redesign <- find_redesign(orgdesign = filedesign, targetdesign = targetdesign, parameters = parameters)
  if(nrow(redesign$Udekk) > 0) khtools::msg("\n-- Filen", orgtable, "mangler tall for ", nrow(redesign$Udekk), "strata. Disse f\u00e5r flagg = 9 under omkoding")
  filter_and_recode_table_duckdb(con = con, tablename = newtable, redesign = redesign, parameters = parameters)
}



#' @title set_rectangularized_cube_design
#' @description
#' rectangularizes cube based on the given design, writes to duckdb
#' @keywords internal
#' @noRd
set_rectangularized_cube_design <- function(colnames, design, parameters, tnfname) {
  FRA <- TIL <- FYLKE <- NULL
  
  DTlist <- list()
  delkolonner <- character(0)
  for (del in names(design)) {
    delkols <- parameters$DefDesign$DelKols[[del]]
    if (all(delkols %in% colnames)) {
      delkolonner <- c(delkolonner, delkols)
      DTlist[[del]] <- data.table::setDT(design[[del]])
    }
  }
  deler <- do.call(expand.grid.dt, DTlist)[, .SD, .SDcols = delkolonner]
  
  rektangularisert <- data.table::data.table()    
  for (Gn in design[["Gn"]][["GEOniv"]]) {
    GEOK <- parameters$GeoKoder[GEOniv == Gn & FRA <= parameters$year & TIL > parameters$year]
    subfylke <- which(GEOK$GEOniv %in% c("G", "V", "S", "K", "F", "B"))
    GEOK$FYLKE <- NA_character_
    GEOK$FYLKE[subfylke] <- substr(GEOK$GEO[subfylke], 1, 2)
    GEOK$FYLKE[GEOK$GEOniv %in% c("H", "L")] <- "00"
    DELERg <- subset(deler, GEOniv == Gn)
    rektangularisert <- data.table::rbindlist(list(expand.grid.dt(DELERg, GEOK[, list(GEO, FYLKE)]),
                                                   rektangularisert))
  }
  
  khtools::msg("- Skriver rektangularisert", paste0(tnfname, "-design"), "til duckdb...")
  khtools::duckdb_drop_tables(parameters$duck, tnfname)
  khtools::duckdb_write_table(parameters$duck, tablename = tnfname, data = rektangularisert)
}

#' @title get_removed_codes
#' @description fetches info on geo codes removed during rectangularization
#' @noRd
report_removed_codes <- function(orgtable, recttable, parameters){
  orggeo <- DBI::dbGetQuery(parameters$duck, paste0("SELECT DISTINCT GEO FROM ", orgtable))[[1]]
  rectgeo <- DBI::dbGetQuery(parameters$duck, paste0("SELECT DISTINCT GEO FROM ", recttable))[[1]]
  remove <- setdiff(orggeo, rectgeo)
  if(length(remove) == 0) return(invisible(NULL))
  remove_valid <- remove[!grepl("99$", remove)]
  if (length(remove_valid) > 0) {
    khtools::msg("!! GEO ", paste(remove_valid, collapse = ","), " kastes ved rektangularisering!!\n")
    khtools::msg("!! Dessuten kastes ", length(setdiff(remove, remove_valid)), "99-koder!\n")
    r <- paste0(remove, collapse = ", ")
    print(DBI::dbGetQuery(parameters$duck, paste0("SELECT * FROM ", orgtable, " WHERE GEO IN (", r, ")")))
    khtools::msg("#---#\n")
  } else if (length(setdiff(remove, remove_valid)) > 0) {
    khtools::msg("Kaster ", length(setdiff(remove, remove_valid)), "99-koder ved rektangulerisering.\n")
  }
}

set_teller_nevner_names <- function(con, tablename, TNPparameters) {
  khtools::msg("- Setter teller- og nevnernavn")
  cols <- khtools::duckdb_get_columns(con, tablename)
  
  newnames <- cols
  tn <- unlist(TNPparameters[c("TELLERKOL", "NEVNERKOL")], use.names = FALSE)
  tn <- tn[!is.na(tn) & !tn %in% c("", "-")]
  if(length(tn) == 2L && identical(tn[1L], tn[2L])) {
    stop("TELLERKOL og NEVNERKOL kan ikke referere til samme kolonne.", call. = FALSE)
  }
  
  for (type in c("TELLER", "NEVNER")) {
    col <- TNPparameters[[paste0(type, "KOL")]]
    # Manglende teller/nevner er tillatt
    if (is.null(col) || length(col) == 0L || is.na(col) || col %in% c("", "-")) next
    
    # Sjekk at kolonnen finnes
    if(!col %in% cols) {
      stop(sprintf("%sKOL = '%s' finnes ikke i tabellen '%s'.", type, col, tablename), call. = FALSE)
    }
    
    matches <- c(col, paste0(col, c(".f", ".a")))
    idx <- which(cols %in% matches)
    newnames[idx] <- paste0(type, substring(cols[idx], nchar(col) + 1L))
  }
  
  dup_names <- unique(newnames[duplicated(newnames)])
  if(length(dup_names)){
    warning(paste0("\nNB!!! DUPLICATED COLUMN NAMES!",
        "\nThe following column names were duplicated when trying to set ",
        "TELLER and NEVNER according to what is provided in TNP_PROD:\n",
        paste(" -", dup_names, collapse = "\n"), "\nAre you trying to e.g. add a separate NEVNER file to a file already containing NEVNER?"),
      call. = FALSE, immediate. = TRUE)
  }
  
  idx <- which(cols != newnames)
  if(!length(idx)) return(invisible(NULL))
  
  renamecols <- khtools::sql_quote_I(con, cols[idx])
  renamenewnames <- khtools::sql_quote_I(con, newnames[idx])
  sql <- sprintf("ALTER TABLE %s RENAME COLUMN %s TO %s",
                 tablename, renamecols, renamenewnames)
  sql <- paste(sql, collapse = ";\n")
  invisible(DBI::dbExecute(con, sql))
  invisible(NULL)
}

#' @title do_balance_missing_teller_nevner
#' @description
#' Balanserer missing i teller og nevner slik at sumteller og sumnevner er balansert. 
#' @noRd
do_balance_missing_teller_nevner <- function(con, tablename){
  cols <- khtools::duckdb_get_columns(con, tablename)
  if (!all(c("TELLER", "NEVNER") %in% cols)) return(invisible(NULL))
  
  khtools::msg("- Balanserer missing teller og nevner slik at sumNEVNER og sumTELLER er basert p\u00e5 likt antall \u00e5r")
  table_sql <- khtools::sql_quote_I(con, tablename)
  maxf <- 'GREATEST("TELLER.f", "NEVNER.f")'
  
  sql <- sprintf(
    'UPDATE %s 
    SET
      "TELLER.f" = %s,
      "NEVNER.f" = %s,
      TELLER = NULL,
      NEVNER = NULL
    WHERE %s <> 0',
    table_sql, maxf, maxf, maxf
  )
  invisible(DBI::dbExecute(con, sql))
  invisible(NULL)
}

