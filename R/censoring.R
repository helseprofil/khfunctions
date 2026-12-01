set_initial_spvtmp <- function(dt){
  tncols <- intersect(c("TELLER.f", "NEVNER.f"), names(dt))
  if (length(tncols) > 0L) {
    dt[, let(spv_tmp = do.call(pmax, c(.SD, list(na.rm = TRUE)))), .SDcols = tncols]
  }
}

#' @title add_spvflagg
#' @description
#' Legger til eller oppdaterer SPVFLAGG i KUBE basert på spv_tmp
#' Først sikre at spv_tmp er riktig, at ikke det er satt noen .f-kolonner 
#' i snutter som ikke har ført til endret spv_tmp.
#' @noRd
set_spvflagg <- function(parameters){
  con <- parameters$duck
  cols <- khtools::duckdb_get_columns(con, "KUBE")
  flag_cols <- paste0(union(getOption("khfunctions.valcols"), parameters$outvalues), ".f")
  flag_cols <- khtools::sql_quote_I(con, intersect(cols, flag_cols))
  if(length(flag_cols) > 0) {
    max_expr <- sprintf("GREATEST(%s)", paste(sprintf("COALESCE(%s, 0)", flag_cols), collapse = ", "))
    invisible(DBI::dbExecute(con,
      sprintf(
        "UPDATE KUBE SET spv_tmp = %s 
        WHERE spv_tmp = 0 AND %s > 0",
        max_expr, max_expr
      )
    ))
  }
  
  # Sett SPVFLAGG basert på spv_tmp
  khtools::duckdb_ensure_columns(con, "KUBE", c(SPVFLAGG = "INTEGER"))
  invisible(DBI::dbExecute(con,
    "UPDATE KUBE
    SET SPVFLAGG =
      CASE
        WHEN spv_tmp IS NULL THEN 0
        WHEN spv_tmp IN (-1, 4) THEN 3
        WHEN spv_tmp = 9 THEN 1
        ELSE spv_tmp
      END
    "
  ))
  
  invisible(NULL)
}

#' @title add_censorinfo_cube
#' @description
#' Initierer prikkeinfo_koloner
#' @param con db connection
#' @param tablename tabellnavn
#' @noRd
add_censorinfo_cube <- function(con, tablename){
  allcols <- khtools::duckdb_get_columns(con, tablename)
  if("spv_tmp" %in% allcols) stop("Pr\u00f8ver \u00e5 legge til prikkekolonner, men disse finnes allerede")
  censorcolumns <- khtools::sql_quote_I(con, c(getOption("kh.prikkeinfo"), "spv_tmp"))
  tbl_sql <- khtools::sql_quote_I(con, tablename)
  addcols <- sprintf("ALTER TABLE %s ADD COLUMN IF NOT EXISTS %s INTEGER DEFAULT 0", tbl_sql, censorcolumns)
  sql_censor <- paste(addcols, collapse = ";\n")
  invisible(DBI::dbExecute(con, sql_censor))
  
  # Set initial spv_tmp
  f_cols<- khtools::sql_quote_I(con, intersect(c("TELLER.f", "NEVNER.f"), allcols))
  sql_spv <- NULL
  if(length(f_cols) == 1L){
    sql_spv <- sprintf(
      "UPDATE %s SET spv_tmp = %s",
      tbl_sql,f_cols)
    invisible(DBI::dbExecute(con, sql_spv))
  } else if(length(f_cols) > 1L){
    sql_spv <- sprintf(
      "UPDATE %s SET spv_tmp = GREATEST(%s)",
      tbl_sql, paste(f_cols, collapse = ", "))
    invisible(DBI::dbExecute(con, sql_spv))
  }
  if(!is.null(sql_spv)) invisible(DBI::dbExecute(con, sql_spv)) 
    
  invisible(NULL)
}

#' @keywords internal
#' @noRd
do_censor_cube <- function(dt, parameters){
  save_filedump_if_requested(dumpname = "PRIKKpre", dt = dt, parameters = parameters)
  on.exit({save_filedump_if_requested(dumpname = "PRIKKpost", dt = dt, parameters = parameters)}, add = TRUE)
  if(is_empty(parameters$Censor_type)){
    khtools::header("Ingen prikking")
    return(dt)
  }

  khtools::header("Starter personvernh\u00e5ndtering (prikking)")  
  if(parameters$Censor_type == "R"){
    do_censor_primary_secondary(dt = dt, parameters = parameters)
  }
  if(parameters$Censor_type == "STATA"){
    khtools::msg("\n** STATA-prikking er aktiv, gj\u00f8r endringer i ACCESS om du \u00f8nsker R-prikking")
    # Må slette verdiene for rader med spv_tmp = 9
    vals <- identify_values(names(dt))
    idx <- which(dt[["spv_tmp"]] == 9)
    data.table::set(dt, i = idx, j = vals, value = NA)
    dims <- find_dims_for_stataprikk(dt = dt, parameters = parameters)
    save_kubespec_csv(spec = parameters$CUBEinformation, dims = dims)
    if("spv_tmp" %in% names(dt)) dt[, spv_tmp := NULL] # must delete if old stata censoring is to be used
    dt <- do_censor_kube_stata(dt = dt, parameters = parameters)
  }
  do_collect_naboprikk(dt = dt)
  return(dt)
}

#' @title do_collect_naboprikk
#' @description
#' Add column "naboprikket", indicating secondary censoring
#' Collects information from columns "naboprikketIomgX"
#' @keywords internal
#' @noRd
do_collect_naboprikk <- function(dt){
  if(!"naboprikket" %in% names(dt)) dt[, naboprikket := 0L]
  naboprikkcols <- grep("^naboprikketIomg", names(dt), value = T)
  if(length(naboprikkcols) > 0) dt[rowSums(dt[, .SD, .SDcols = naboprikkcols]) > 0, naboprikket := 1L]
}

#' @title do_censor_primary_secondary
#' @description 
#' - 1. Primary censoring 
#' - 2. Serie censoring (weak or high proportion of primary censoring)
#' - 3. Secondary censoring
#' @param dt cube
#' @param parameters parameters
#' @keywords internal
#' @noRd
do_censor_primary_secondary <- function(dt, parameters){
  limits <- get_censor_limits(spec = parameters$CUBEinformation)
  alltriangles <- get_censor_triangles(parameters = parameters)
  # CHECK TRIANGLE VALUES - verdiene i et triangel må eksistere i kuben
  # Trenger ikke sjekke geotriangler som er maskinelle, men manuelt angitte triangler bør sjekkes for feil. 
  dims <- intersect(c(getOption("kh.dim.standard"), parameters$tabnames), names(dt))
  data.table::setkeyv(dt, c(dims))
  warn_if_special_triangles(alltriangles = alltriangles)
  
  do_censor_primary(dt = dt, limits = limits)
  do_censor_serie(dt = dt, limits = limits, dims = dims)
  if(length(alltriangles) > 0){
    khtools::msg("\n** NABOPRIKKING p\u00e5:", names(alltriangles))
    do_naboprikk(dt = dt, alltriangles = alltriangles, limits = limits, dims = dims)
  } else {
    khtools::msg("** Ingen naboprikking satt opp")
  }
  valuesF <- paste0(identify_values(names(dt)), ".f")
  dt[spv_tmp %in% c(3,4), (valuesF) := 3] 
  # Disse brukes Foreløpig til å sette spvflagg. Disse kan endres i postprosess-script.
}

#' @title do_censor_primary
#' @description
#' Initial censoring of numbers below the limit for censoring
#' TELLER, NEVNER-TELLER, NEVNER
#' DEV: 
#' For evt spesialverdier som skal aksepteres, f.eks. mobbing = 0, kan dette også legges i access 
#' og settes som unntak her. Kan settes som spesialgrense og inkluderes i limits.
#' Dersom høye tall skal aksepteres, bør også nevner-teller-prikking kunne slås av.
#' @keywords internal
#' @noRd
do_censor_primary <- function(dt, limits){
  khtools::msg("** Prim\u00e6rprikking:")
  if(is_not_empty(limits$TELLER)){
    khtools::msg("*** Teller og teller-nevner <=", limits$TELLER)
    idx <- which(dt[["spv_tmp"]] != 9 & 
                   (dt[["sumTELLER"]] <= limits$TELLER | dt[["sumNEVNER"]] - dt[["sumTELLER"]] <= limits$TELLER))
    data.table::set(dt, i = idx, j = c("pvern", "orgprikket", "spv_tmp"), value = list(1L, 1L, 3L))
  }
  if(is_not_empty(limits$NEVNER)){
    khtools::msg("*** Nevner <=", limits$NEVNER)
    idx <- which(dt[["spv_tmp"]] != 9 & dt[["sumNEVNER"]] <= limits$NEVNER)
    data.table::set(dt, i = idx, j = c("pvern", "orgprikket", "spv_tmp"), value = list(1L, 1L, 3L))
  }
  khtools::msg("- Antall prim\u00e6rprikker i filen: ", dt[orgprikket == 1L, .N])
}

#' @title do_censor_serie
#' @description
#' Serieprikker på grensene som er satt i options anon_svakandel og anon_hullandel
#' Rader med spv_tmp = 9 (missing inn eller kan ikke brukes) teller i dag med i 
#' nevner når andelen svake eller prikkede rader skal beregnes. 
#' De kan holdes utenfor ved å filtrere på spv_tmp != 9 når proporsjonene beregnes
#' DEV:
#' Må håndtere evt spesialverdier som skal aksepteres, de kan ikke regnes som prikket her heller.
#' @keywords internal
#' @noRd
do_censor_serie <- function(dt, limits, dims){
  weak <- NULL
  
  seriedims <- setdiff(dims, "AAR")
  primary_limit <- getOption("khfunctions.anon_hullandel")
  weak_limit <- getOption("khfunctions.anon_svakandel")
  helper_columns <- c("weak", "propweak", "propprimary")
  data.table::set(dt, j = helper_columns, value = 0)
  
  data.table::set(dt, i = which(dt[["sumTELLER"]] <= limits$STATTOL & dt[["spv_tmp"]] != 9), j = "weak", value = 1L)
  dt[spv_tmp != 9, let(propweak = mean(weak, na.rm = T), propprimary = mean(orgprikket, na.rm = T)), by = seriedims]
  
  idx <- which(dt[["spv_tmp"]] != 9 & (dt[["propweak"]] > weak_limit | dt[["propprimary"]] > primary_limit))
  data.table::set(dt, i = idx, j = c("serieprikket", "spv_tmp"), value = list(1L, 4L))
  khtools::msg("\n** Serieprikker dersom tidsserien har:\n*** Andel personvernprikker >", primary_limit, 
             "\n*** Andel sumTELLER <=", limits$STATTOL, ">", weak_limit)
  khtools::msg("- Antall serieprikker: ", dt[serieprikket == 1, .N])
  data.table::set(dt, j = helper_columns, value = NULL)
}

#' @description Written with assistance from copilot
#' @keywords internal
#' @noRd
do_naboprikk <- function(dt, alltriangles, limits, dims){
  skal_naboprikkes <- rid__ <- antpvern <- sumtellerprikk <- sumnevnerprikk <- ant_available <- NULL
  
  dt[, skal_naboprikkes := !(spv_tmp %in% c(2,9))]
  nyeprikker <- 1L
  iteration  <- 1L
  max_serie_rounds <- 3L
  force_runde <- TRUE
  dt[, rid__ := .I]
  if(is_empty(limits$TELLER)) limits[["TELLER"]] <- -1
  if(is_empty(limits$NEVNER)) limits[["NEVNER"]] <- -1
  
  # Forhåndsberegn strata per dimensjon (inkluderer AAR automatisk fordi dims inneholder AAR)
  strata_cols <- setNames(paste0("strata__", names(alltriangles)), names(alltriangles))
  for (censordim in names(alltriangles)){
    otherdims <- setdiff(dims, censordim)     # AAR er med her dersom det ligger i dims
    sc <- strata_cols[[censordim]]
    dt[skal_naboprikkes == TRUE, (sc) := .GRP, by = otherdims]
    data.table::setindexv(dt, c(sc, censordim))  # indeks, ikke key
  }
  
  while (nyeprikker > 0L || force_runde){
    itcol <- paste0("naboprikketIomg", iteration)
    data.table::set(dt, j = itcol, value = 0L)
    
    for(censordim in names(alltriangles)){
      triangles <- alltriangles[[censordim]]
      sc <- strata_cols[[censordim]]
      cd <- censordim
      
      for(i in seq_along(triangles)){
        tri <- triangles[[i]]
        tri_levels_base <- if(is.atomic(tri)){
          tri
        } else {
          tri$base
        }
        
        if (length(tri_levels_base) == 0L) next
        
        in_triangle <- if(is.character(dt[[cd]])){
          dt[[cd]] %chin% tri_levels_base
        } else {
          dt[[cd]] %in% tri_levels_base
        } 
        
        # 1) Problemstrata:
        #    - antpvern og sumtellerprikk teller KUN pvern==1 (serieprikk teller ikke her)
        #    - minst to tilgjengelige kandidater (pvern==0) må finnes
        stats <- dt[skal_naboprikkes == TRUE & in_triangle, list(
          antpvern       = sum(pvern == 1L, na.rm = TRUE),
          sumtellerprikk = sum(sumTELLER[pvern == 1L], na.rm = TRUE),
          sumnevnerprikk = sum(sumNEVNER[pvern == 1L], na.rm = TRUE),
          ant_available  = sum(pvern == 0L, na.rm = TRUE)
        ), by = sc]
        
        prob <- stats[antpvern == 1L | (antpvern > 1L & (sumtellerprikk <= limits$TELLER | sumnevnerprikk <= limits$NEVNER) & ant_available >= 2L), .SD[[1]],.SDcols = sc]
        if (length(prob) == 0L) next
        
        # 2) Prioritetskart for trekanten: NAVN-basert oppslag (kritisk når nivåene er numeric)
        #    Lavest prioritet = sist i tri_levels => høyest rank-verdi
        # rank_map <- setNames(seq_along(tri_levels), as.character(tri_levels))
        # pri_vec  <- unname(rank_map[as.character(dt[[cd]])])
        
        # 3) Serie-kandidat (pvern==0 & serieprikket==1): velg ÉN per strata, lavest prioritet
        ser <- dt[in_triangle & dt[[sc]] %in% prob & pvern == 0L & serieprikket == 1L,
                  {
                    tri_levels_sc <- order_for_sc(tri, .SD)
                    rank_map_sc <- setNames(seq_along(tri_levels_sc), as.character(tri_levels_sc))
                    pri <- unname(rank_map_sc[as.character(.SD[[cd]])]) # ta ut prioritet for disse radene
                    if (all(is.na(pri))) {
                      list(rowid = integer())
                    } else {
                      k <- which.max(pri)
                      list(rowid = rid__[k])
                    }
                  },
                  by = sc
        ]
        
        serierowids <- if(nrow(ser) > 0L){
          unique(ser$rowid)
        } else {
          integer()
        }
        
        noncensoredrowids <- integer()
        # Strata som fortsatt trenger kandidat (ingen serie funnet, etter runder som bare får bruke serieprikker)
        if(iteration > max_serie_rounds){
          target <- if(nrow(ser) > 0L){
            setdiff(prob, ser[[sc]])
          } else {
            prob
          }
          
          if(length(target) > 0L){
            nonc_dt <- dt[in_triangle & dt[[sc]] %in% target & pvern == 0L & (is.na(serieprikket) | serieprikket == 0L),
                          {
                            tri_levels_sc <- order_for_sc(tri, .SD)
                            rank_map_sc <- setNames(seq_along(tri_levels_sc), as.character(tri_levels_sc))
                            list(rowid = rid__, pri = unname(rank_map_sc[as.character(.SD[[cd]])]))
                          },
                          by = sc
            ]
            data.table::setorderv(nonc_dt, c(sc, "pri"), c(1, -1))
            
            if (nrow(nonc_dt) > 0L) {
              noncensoredrowids <- nonc_dt[, .SD[1L], by = sc]$rowid
            }
          }
        }
        
        # 5) Oppdater i én batch for denne trekanten
        rows_to_censor <- unique(c(serierowids, noncensoredrowids))
        if (length(rows_to_censor) > 0L) {
          idx <- which(dt[["rid__"]] %in% rows_to_censor)
          data.table::set(dt, i = idx, j = c(itcol, "pvern", "spv_tmp"), value = list(1L, 1L, 3L))
        }
      }
    }
    nyeprikker <- collapse::fsum(dt[[itcol]])
    onlyserie <- ifelse(iteration <= max_serie_rounds, " (bare serieprikker brukt)", "")
    khtools::msg(paste0("- Antall nye prikker i runde ", iteration, ": ", nyeprikker, onlyserie))
    force_runde <- iteration <= max_serie_rounds
    iteration <- iteration + 1L
  }
  data.table::set(dt, j = c(unname(strata_cols), "rid__", "skal_naboprikkes"), value = NULL)
}

#' @title get_censor_limits
#' @description Fetch censor limits from access
#' @keywords internal
#' @noRd
get_censor_limits <- function(spec){
  limits <- list()
  limits[["TELLER"]] <- ifelse(is_not_empty(spec$Stata_PRIKK_T), spec$Stata_PRIKK_T, spec$PRIKK_T)
  limits[["NEVNER"]] <- ifelse(is_not_empty(spec$Stata_PRIKK_N), spec$Stata_PRIKK_N, spec$PRIKK_N)
  limits[["STATTOL"]] <-ifelse(is_not_empty(spec$Stata_STATTOL_T), spec$Stata_STATTOL_T, spec$STATTOL_T)
  return(limits)
}

#' @title get_censor_triangles
#' @description Fetch censor triangles from access
#' @keywords internal
#' @noRd
get_censor_triangles <- function(parameters){
  spec <- parameters$CUBEinformation
  naboprikkdims <- grep("nabopr", names(spec), value = T)
  spc <- data.table::as.data.table(spec[naboprikkdims])
  for(dim in naboprikkdims){
    if(is_empty(spc[[dim]])){
      spc[, names(.SD) := NULL, .SDcols = dim]
      naboprikkdims <- setdiff(naboprikkdims, dim)
    }
  }
  dims <- setNames(naboprikkdims, toupper(gsub("Stata_nabopr([^_]+).*$", "\\1", naboprikkdims)))
  out <- list()
  for(dim in names(dims)){
    trianglecol <- dims[[dim]]
    out[[dim]] <- spec[[trianglecol]]
  }
  
  if("SPES" %in% names(out)){
    correctname <- sub("(.*)~.*", "\\1", spc[["Stata_naboprSpes"]])
    names(out)[names(out) == "SPES"] <- correctname
  }
  
  if(isTRUE(parameters$CUBEinformation$GEO_NABOPRIKK)){
    out[["GEO"]] <- get_geonabotriangles(parameters = parameters)
  }
  
  out <- clean_triangles(list = out)
  return(out)
}

#' @title get_geonabotriangles
#' @description Fetch geo triangles from options and filters to geolevels in file
#' @keywords internal
#' @noRd
get_geonabotriangles <- function(parameters){
  geolevels <- strsplit(parameters$CUBEinformation$GEOniv, ",")[[1]]
  alltriangles <- getOption("khfunctions.geoprikk")
  out <- character()
  for(i in names(alltriangles)){
    levels <- strsplit(i, "")[[1]]
    if(i == "LKS") levels <- c("K", "B", "V")
    if(all(levels %in% geolevels)) out <- paste0(out, alltriangles[[i]])
  }
  return(out)
}

#' @title clean_triangles
#' @description Converts triangles to list of values in each triangle, handling special variants aswell
#' Written with assistance from copilot
#' @keywords internal
#' @noRd
clean_triangles <- function(list){
  if(length(list) == 0) return(invisible(NULL))
  for(dim in names(list)){
    content <- list[[dim]]
    tokens <- regmatches(content, gregexpr("\\{[^}]*\\}", content))[[1]]
    tokens <- gsub("^\\{|\\}$", "", tokens)
    
    out_dim <- vector("list", length(tokens))
    for (i in seq_along(tokens)) {
      x <- trimws(tokens[i])
      
      parens <- regmatches(x, gregexpr("\\([^)]*\\)", x))[[1]]
      if (length(parens) == 0L) {
        base_vec <- strsplit(x, ",")[[1]]
        out_dim[[i]] <- trimws(base_vec)
      } else {
        first_paren_pos <- regexpr("\\(", x)
        base_part <- substr(x, 1L, first_paren_pos - 1L)
        base_vec <- if(nchar(trimws(base_part))>0L) {
          trimws(strsplit(base_part, ",")[[1]])
        } else character(0)
        
        variants <- lapply(parens, function(p){
          s <- gsub("^\\(|\\)$", "", p)
          s <- sub("\\s+if\\s+", "_if_", s, ignore.case = TRUE)
          parts <- strsplit(s, "_if_")[[1]]
          
          ord_vec <- if(length(parts) >= 1L) trimws(strsplit(parts[1], ",")[[1]]) else character(0)
          cond_str <- if(length(parts) >= 2L) trimws(parts[2]) else stop("Variant mangler _if_-betingelse")
          cond_str <- normalize_cond(cond_str)
          
          list(
            order   = ord_vec,
            cond    = parse(text = cond_str)[[1]],  
            cond_raw = cond_str
          )
        })
        
        out_dim[[i]] <- list(base = base_vec, variants = variants)
      }
    }
    
    
    list[[dim]] <- out_dim
  }
  return(list)
}

#' @keywords internal
#' @noRd
normalize_cond <- function(s){
  # s <- gsub("==\\s*([A-Za-zÆØÅæøå_][A-Za-z0-9_ÆØÅæøå]*)", '=="\\1"', s, perl = TRUE)
  s <- gsub(
    "==\\s*([A-Za-z\u00c6\u00d8\u00c5\u00e6\u00f8\u00e5_][A-Za-z0-9_\u00c6\u00d8\u00c5\u00e6\u00f8\u00e5]*)",
    '=="\\1"',
    s,
    perl = TRUE
  )
  s
}

#' @description Written with assistance from copilot
#' @keywords internal
#' @noRd
order_for_sc <- function(tri, subdt){
  if (is.atomic(tri)) return(as.character(tri))
  
  if (!is.null(tri$variants) && length(tri$variants)) {
    env <- as.list(subdt[1L])
    for (v in tri$variants){
      ok <- tryCatch(isTRUE(eval(v$cond, envir = env, enclos = parent.frame())),
                     error = function(e) FALSE)
      if (ok) return(as.character(v$order))
    }
  }
  
  return(as.character(tri$base))
}

#' @description Written with assistance from copilot
#' @keywords internal
#' @noRd
warn_if_special_triangles <- function(alltriangles) {
  special_dims <- names(alltriangles)[vapply(alltriangles, function(tris) {
    any(vapply(tris, function(tri) {
      is.list(tri) && !is.null(tri$variants) && length(tri$variants) > 0L
    }, logical(1L)))
  }, logical(1L))]
  
  if (length(special_dims) > 0L) {
    khtools::msg("*** Spesialstrata oppdaget for dimensjonene: ",
        paste(special_dims, collapse = ", "),
        "\n- Dette kan \u00f8ke kj\u00f8retiden for naboprikking pga betingede trekanter.\n")
  } 
}





#' @title do_censor_kube_stata
#' @description
#' Reads censoring information from ACCESS. 
#' If Stata_PRIKK parameters are set, the STATA censoring script (by Jørgen Meisfjord) 
#' is run using the do_stata_processing function
#' @param dt data file to be censored
#' @param parameters cube parameters
#' @keywords internal
#' @noRd
do_censor_kube_stata <- function(dt, parameters){
  sfile <- file.path(getOption("kh.paths")$snuttdir, getOption("khfunctions.stataprikking"))
  script <- paste0('include "', sfile, '"')
  dt <- do_stata_processing(dt = dt, script = script, parameters = parameters)
  return(dt)
}

#' @keywords internal
#' @noRd
get_geonaboprikk_triangles <- function(){
  data.table::data.table("Stata_naboprGeo_LF" = paste0("niva1", getOption("khfunctions.geoprikk")$LF),
                         "Stata_naboprGeo_FK" = paste0("niva2", getOption("khfunctions.geoprikk")$FK),
                         "Stata_naboprGeo_KB" = paste0("niva3", getOption("khfunctions.geoprikk")$KB),
                         "Stata_naboprGeo_KV" = paste0("niva4", getOption("khfunctions.geoprikk")$LKS))
}

#' @title save_kubespec_csv (ybk)
#' @description Saves ACCESS specs + list of dimensions to be used in STATA censoring
#' @keywords internal
#' @noRd
save_kubespec_csv <- function(spec, dims = NULL){
  DIMS <- NULL
  rootDir <- file.path(fs::path_home(), "helseprofil")
  if (!fs::dir_exists(rootDir))
    fs::dir_create(rootDir)
  
  specDF <- data.table::as.data.table(spec)
  varStata <- grep("^Stata", names(specDF), value = TRUE)
  varSpec <- c("KUBE_NAVN", varStata)
  varDF <- specDF[, .SD, .SDcols = varSpec]
  if(!is.null(dims)) varDF[, DIMS := list(dims)]
  fileSpec <- file.path(rootDir, "kubespec.csv")
  data.table::fwrite(varDF, fileSpec, sep = ";", sep2 = c("", " ", ""))
  return(invisible(specDF))
}

#' find_dims (vl)
#' 
#' Helper function for kube_spec, finding dimensions in KUBE
#' @keywords internal
#' @noRd
find_dims_for_stataprikk <- function(dt, parameters){
  alldims <- c(getOption("kh.dim.standard"), parameters$tabnames)
  alldims[alldims %in% names(dt)]
}
