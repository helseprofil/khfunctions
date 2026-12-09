#' @keywords internal
#' @noRd
control_cube_output <- function(outputlist, parameters){
  khtools::msg("\n\n---\n* Kvalitetskontroll:\n---")
  all_checks <- numeric()
  all_checks <- c(all_checks, control_censoring(dt = outputlist$QC, parameters = parameters))
  all_checks <- c(all_checks, control_standardization(dt = outputlist$ALLVIS, parameters = parameters))
  all_checks <- c(all_checks, control_aggregation(dt = outputlist$KUBE, parameters = parameters))
  if(sum(all_checks) == 0){
    khtools::msg("\n\n---\n* Alle sjekker passert!\n---\n")
  } else {
    khtools::msg("\n\n---\n* Noen av sjekkene feilet, manuell kontroll n\u00f8dvendig!\n---\n")
  }
  report_n_unique_geoniv(d = unique(outputlist$KUBE[, .SD, .SDcols = c("GEOniv", "GEO")]))
  control_meis_rate(dt = outputlist$KUBE, parameters = parameters)
  control_rate_lks(dt = outputlist$KUBE, parameters = parameters)
  control_meis_over_max(dt = outputlist$ALLVIS, parameters = parameters)
}

#' @keywords internal
#' @noRd
control_censoring <- function(dt, parameters){
  khtools::msg("\n* Sjekker prikking (verdier under grensen):")
  if(is_empty(parameters$Censor_type)){ 
    khtools::msg("- Kube ikke prikket")
    return(0)
  }
  teller_ok <- teller_nevner_ok <- nevner_ok <- TRUE
  tellerlim <- parameters$CUBEinformation[[ifelse(parameters$Censor_type == "STATA", "Stata_PRIKK_T", "PRIKK_T")]]
  nevnerlim <- parameters$CUBEinformation[[ifelse(parameters$Censor_type == "STATA", "Stata_PRIKK_N", "PRIKK_N")]]
  is_tellerlim <- is_not_empty(tellerlim)
  is_nevnerlim <- is_not_empty(nevnerlim)
  
  if(is_tellerlim){
    teller_ok <- dt[sumTELLER_uprikk <= tellerlim, .SD, .SDcols = parameters$outvalues]
    teller_ok <- nrow(teller_ok) == 0 || all(is.na(teller_ok))
  }
  if(is_tellerlim & "sumTELLER_uprikk" %in% names(dt)){
    teller_nevner_ok <- dt[sumNEVNER_uprikk - sumTELLER_uprikk <= tellerlim, .SD, .SDcols = parameters$outvalues]
    teller_nevner_ok <- nrow(teller_nevner_ok) == 0 || all(is.na(teller_nevner_ok))
  } 
  if(is_nevnerlim){
    nevner_ok <- dt[sumNEVNER_uprikk <= nevnerlim, .SD, .SDcols = parameters$outvalues]
    nevner_ok <- nrow(nevner_ok) == 0 || all(is.na(nevner_ok))
  }
  checks <- setNames(c(teller_ok, teller_nevner_ok, nevner_ok), c("TELLER", "TELLER-NEVNER", "NEVNER"))
  
  if(all(checks)){
    khtools::msg("- Alle verdier under satte grenser, prikking OK!")
    return(0)
  }
  if(any(!checks)){
    notok <- paste(names(checks)[which(!checks)], collapse = ", ")
    khtools::msg("- OBS! noe er galt med prikkingen av: ", notok, ", IKKE OK", sep = "")
    return(1)
  }
}

control_standardization <- function(dt, parameters){
  khtools::msg("\n* Sjekker standardiserings\u00e5r")
  if(parameters$CUBEinformation$REFVERDI_VP != "P"){
    khtools::msg("- Kube ikke standardisert")
    return(0)
  }
  if(parameters$CUBEinformation$REFVERDI_VP == "P" & grepl("UNGDATA", parameters$name)){
    khtools::msg("- UNGDATA-kube, standardiseres ikke mot siste \u00e5r, OK!")
    return(0)
  }
  refverdi <- parameters$CUBEinformation$REFVERDI
  aarh <- as.numeric(sub("\\d{4}_(\\d{4})", "\\1", max(dt$AAR)))
  if(grepl("SISTE", refverdi, ignore.case = TRUE) || grepl(aarh, refverdi)){
    khtools::msg("- Standardisert mot siste \u00e5r/periode, OK!")
    return(0)
  }
  
  khtools::msg("- OBS! Kube ikke standardisert mot siste \u00e5r, IKKE OK!")
  return(1)
}


control_aggregation <- function(dt, parameters){
  khtools::msg("\n* Sjekker aggregering mellom geoniv\u00e5")
  n_teller <- dt[!is.na(sumTELLER), .N]
  n_nevner <- dt[!is.na(sumNEVNER), .N]
  if(n_teller == 0 && n_nevner == 0){
    khtools::msg("- Ingen ikke-missing teller/nevner i filen, skippet")
    return(0)
  }
  LF <- compare_geolevels(dt = dt, level = "F", parameters = parameters)
  FK <- compare_geolevels(dt = dt, level = "K", parameters = parameters)
  BK <- compare_geolevels(dt = dt, level = "B", parameters = parameters)
  VKB <- compare_geolevels(dt = dt, level = "V", parameters = parameters)
  
  comparisons <- LF + FK + BK + VKB
  if(comparisons > 0){
    khtools::msg("- Summen av lavere niv\u00e5 er st\u00f8rre enn h\u00f8yere niv\u00e5, noe er feil med aggregeringen, IKKE OK!")
    return(1)
  }
  return(0)
}

#' @title compare_geolevels
#' @description compare geolevels to check aggregation. 
#' @param dt data
#' @keywords internal
#' @noRd
compare_geolevels <- function(dt, level = c("F", "K", "B", "V"), parameters){
  overniv_kode <- NULL
  
  level <- match.arg(level)
  if(!level %in% unique(dt$GEOniv)) return(0)
  parents <- switch(level,
                    "F" = collapse::funique(dt[GEOniv == "L", GEO]),
                    "K" = collapse::funique(dt[GEOniv == "F", GEO]),
                    "B" = collapse::funique(substr(dt[GEOniv == "B", GEO], 1, 4)),
                    "V" = sub("00$", "", collapse::funique(substr(dt[GEOniv == "V", GEO], 1, 6))))
  if(length(parents) == 0){
    khtools::msg("- Ingen rader funnet for overniv\u00e5, sjekk ikke utf\u00f8rt")
    return(0)
  } 
  overniv_name <- switch(level,
                         "F"="L", "K"="F", "B"="K", "V"="K/B")
  dims <- c("GEOniv", setdiff(parameters$outdimensions, "GEO"))
  d <- data.table::copy(dt[GEOniv == level | GEO %in% parents, .SD, .SDcols = c(dims, c("GEO", "sumTELLER", "sumNEVNER"))])
  d[GEOniv != level, GEOniv := overniv_name]
  if(level == "F"){
    d[, overniv_kode := "0"]
  } else {
    cropgeo <- switch(level, "K" = 2, "B" = 4, "V" = 6)
    d[, overniv_kode := sub("00$", "", substr(GEO, 1, cropgeo))]
  }
  
  khtools::msg("\n- Sjekker", switch(level, "F"="Fylke", "K"="Kommune", "B"="Bydel", "V"="Levek\u00e5rsoner"))
  check_teller <- d[!is.na(sumTELLER), .N] > 0
  check_nevner <- d[!is.na(sumNEVNER), .N] > 0
  
  if(!check_teller && !check_nevner){
    khtools::msg("-- Ingen ikke-missing teller/nevner, sjekk skippet")
    return(0)
  }
  
  t_ok <- n_ok <- TRUE
  
  g <- collapse::GRP(d, c(dims, "overniv_kode"))
  if(check_teller){
    sumT_check <- check_value(d = d, value = "sumTELLER", g = g, overniv = overniv_name, underniv = level)
    t_ok <- sumT_check[, .N] == 0
    if(t_ok) khtools::msg("-- sumTELLER for GEOniv='", level, "' er mindre eller lik '", overniv_name, "' i alle strata, OK!", sep = "")
    if(!t_ok){
      khtools::msg("-- sumTELLER for GEOniv='", level, "' er ST\u00d8RRE enn overkategorien, IKKE OK, se utslag i egen tabell!", sep = "")
      View(sumT_check, title = paste0("sumTELLER_check_", level, "_vs_", overniv_name))
    }
  }
  
  if(check_nevner){
    sumN_check <- check_value(d = d, value = "sumNEVNER", g = g, overniv = overniv_name, underniv = level)
    n_ok <- sumN_check[, .N] == 0
    if(n_ok) khtools::msg("-- sumNEVNER for GEOniv='", level, "' er mindre eller lik '", overniv_name, "' i alle strata, OK!", sep = "")
    if(!n_ok){
      khtools::msg("-- sumNEVNER for GEOniv='", level, "' er ST\u00d8RRE enn '", overniv_name, "', IKKE OK!, se utslag i egen tabell!", sep = "")
      View(sumN_check, title = paste0("sumNEVNER_check_", level, "_vs_", overniv_name))
    }
  }
  report_value_totals(d = d, overniv = overniv_name, underniv = level)

  if(t_ok && n_ok) return(0)
  return(1)
}

#' @title report_value_totals
#' @description helper function for compare_geolevels. reports total values of underniv, overniv and ratio, to catch if underniv is much smaller. 
#' @param dt data
#' @keywords internal
#' @noRd
report_value_totals <- function(d, overniv, underniv){
  value <- ratio <- x <- y <- NULL
  
  out <- data.table::data.table(value = c("sumTELLER", "sumNEVNER"), x = NA_real_, y = NA_real_, ratio = NA_real_)
  cols <- c(overniv, underniv)
  data.table::setnames(out, c("x", "y"), cols)
  
  for(val in c("sumTELLER", "sumNEVNER")){
    if(val %in% names(d)){
      totals <- as.list(collapse::fsum(d[[val]], g = collapse::GRP(d, "GEOniv")))
      out[value == val, (cols) := totals[cols]]
      out[value == val, ratio := round(x / y, 3), env = list(x = underniv, y = overniv)]
    }
  }
  khtools::msg("-- Totalverdier:\n")
  print(out, row.names = F, print.keys = F, class = F)
}

#' @title check_value
#' @description helper function for compare_geolevels
#' @param d data
#' @param value value column name
#' @param g GRP object to make comparisons in all strata
#' @keywords internal
#' @noRd
check_value <- function(d, value, g, overniv, underniv){
  out <- data.table::copy(g[["groups"]])
  data.table::set(out, j = value, value = collapse::fsum(d[[value]], g = g))
  out <- data.table::dcast(out, formula = ... ~ GEOniv, value.var = value)
  diff <- out[[overniv]] - out[[underniv]]
  data.table::set(out, j = "diff", value = diff)
  return(out[diff < 0])
}

#' @title report_n_unique_geoniv
#' @description
#' summarize N unique geo codes per level
#' @param d data
#' @keywords internal
#' @noRd
report_n_unique_geoniv <- function(d){
  khtools::msg("* Antall unike (forventet):")
  for(geoniv in intersect(c("F", "K", "B", "V"), unique(d$GEOniv))){
    label <- switch(geoniv,
                    "F" = "fylker",
                    "K" = "kommuner",
                    "B" = "bydeler",
                    "V" = "levek\u00e5rssoner")
    forventet <- switch(geoniv,
                        "F" = getOption("khfunctions.forventet")[["F"]],
                        "K" = getOption("khfunctions.forventet")[["K"]],
                        "B" = getOption("khfunctions.forventet")[["B"]],
                        "V" = getOption("khfunctions.forventet")[["V"]])
    khtools::msg(paste0("- ", label, ": ", unique(d[GEOniv == geoniv, length(unique(GEO))]),
                        " (", forventet, ")"))
  }
  if("V" %in% unique(d$GEOniv)){
    khtools::msg(paste0("- kommuner/bydeler med levek\u00e5rssonedata: ", 
                                 length(sub("00$", "", collapse::funique(substr(d[GEOniv == "V", GEO], 1, 6)))),
                        " (", getOption("khfunctions.forventet")[["V_n"]], ")"
    ))
  }
}


#' @keywords internal
#' @noRd
control_meis_rate <- function(dt, parameters){
  if(!requireNamespace("qualcontrol", quietly = TRUE)) {
    stop("Pakken 'qualcontrol' m\u00e5 v\u00e6re installert for \u00e5 kj\u00f8re denne kvalitetskontrollen.", call. = FALSE)
  }
  `ratio, %` <- NULL
  
  if(parameters$CUBEinformation$REFVERDI_VP != "P") return(invisible(NULL))
  khtools::msg("\n* Sjekker forholdet mellom MEIS og RATE")
  cols <- c(parameters$outdimensions, "MEIS", "RATE", "SPVFLAGG")
  cols <- sub("AAR", "AARh", cols)
  d <- dt[!is.na(MEIS), .SD, .SDcols = cols]
  
  for(dim in setdiff(parameters$outdimensions, c("GEO", "AARh"))){
    tot <- qualcontrol:::find_total(cube = d, dim = dim)
    if(!is.na(tot)) d <- d[d[[dim]] == tot]
    if(!is.na(tot) | length(unique(d[[dim]])) == 1) d[, names(.SD) := NULL, .SDcols = dim]
  }

  d[, let(diff = round(MEIS - RATE, 2), `ratio, %` = round(100*MEIS/RATE, 2))]
  d[, let(MEIS = round(MEIS, 2), RATE = round(RATE, 2))]
  khtools::msg("- Diff og ratio (%) p\u00e5 landsniv\u00e5 per \u00e5r:\n")
  d_country <- d[GEO == 0]
  print(d_country[order(-AARh)], nrows = nrow(d_country))
  
  khtools::msg("\n- St\u00f8rste (begge veier) diff og ratio (%) - ekskludert landstall):")
  khtools::msg("\n-- Hele kuben\n")
  
  d <- d[GEO != 0 & !is.nan(`ratio, %`)][order(`ratio, %`, decreasing = T)]
  if(nrow(d) <= 10){
    print(d)
  } else {
    print(d[c(1:5, seq(.N-4, .N))])
  }
  
  khtools::msg("\n-- Bare uprikkede tall som skal publiseres\n")
  d <- d[SPVFLAGG == 0][order(`ratio, %`, decreasing = T)]
  if(nrow(d) <= 10){
    print(d)
  } else {
    print(d[c(1:10, seq(.N-9, .N))])
  }
}

control_meis_over_max <- function(dt, parameters){
  if(parameters$CUBEinformation$REFVERDI_VP != "P") return(invisible(NULL))
  khtools::msg("\n* Sjekker om det eksisterer noen rader med MEIS > RATESKALA i ALLVIS-filen")
  max <- parameters$CUBEinformation$RATESKALA
  n_over <- dt[MEIS > max, .N]
  if(n_over > 0){
    khtools::msg("-", n_over, "rader funnet med MEIS > ", max, "\n\n")
    print(dt[MEIS > max])
  } else {
    khtools::msg("- Ingen slike rader funnet, alt OK!")
  }
}

#' @title control_rate_lks
#' @description check if MEIS/RATE for parent geo is between min/max LKS-value.
#' @param dt data
#' @param parameters parameters from lagKUBE
#' @keywords internal
#' @noRd
control_rate_lks <- function(dt, parameters){
  if(!grepl("V", parameters$CUBEinformation$GEOniv)) return(invisible(NULL))
  kommune <- N <- overniv_sumteller <- lks_sumteller <- overniv_sumnevner <- lks_sumnevner <- overniv <- lks_min <- lks_max <- retning <- n_lks_med_tall <- NULL
  
  overcat <- sub("00$", "", collapse::funique(substr(dt[GEOniv == "V", GEO], 1, 6)))
  val <- data.table::fcase("MEIS" %in% parameters$outvalues, "MEIS",
                           "RATE" %in% parameters$outvalues, "RATE",
                           default = NA_character_)
  if(is.na(val)){
    khtools::msg("\n* Kuben inneholder ikke MEIS eller RATE, sjekk av levek\u00e5rssoner skippet")
    return(invisible(NULL))
  } else {
    khtools::msg(paste0("\n\n* Sjekker ", val, "-niv\u00e5 for levek\u00e5rssoner mot sitt overniv\u00e5"))
  }
  
  dims <- parameters$outdimensions
  tncols <- intersect(names(dt), c("sumTELLER", "sumNEVNER"))
  d <- data.table::copy(dt)[(GEOniv == "V" | GEO %in% overcat), .SD, .SDcols = c("GEOniv", dims, val, tncols, "spv_tmp")]
  d[, kommune := sub("00$", "", substr(GEO, 1, 6))]
  data.table::set(d, j = val, value = round(d[[val]], 1))
  bycols <- c("kommune", setdiff(dims, "GEO"))
  
  d <- d[, N := .N, by = bycols][N > 2]
  
  g <- collapse::GRP(d, bycols)
  res <- collapse::add_vars(g[["groups"]],
                            N_lks = collapse::fndistinct(data.table::fifelse(d[["GEOniv"]] == "V", d[["GEO"]], NA_character_), g = g),
                            overniv = collapse::fmax(data.table::fifelse(d[["GEOniv"]] == "V", NA_real_, d[[val]]), g = g),
                            lks_min = collapse::fmin(data.table::fifelse(d[["GEOniv"]] == "V", d[[val]], NA_real_), g = g),
                            lks_max = collapse::fmax(data.table::fifelse(d[["GEOniv"]] == "V", d[[val]], NA_real_), g = g),
                            overniv_sumteller = collapse::fmax(data.table::fifelse(d[["GEOniv"]] == "V", NA_real_, d[["sumTELLER"]]), g = g),
                            lks_sumteller = collapse::fsum(data.table::fifelse(d[["GEOniv"]] == "V", d[["sumTELLER"]], NA_real_), g = g))
  res[, let(teller_diff = overniv_sumteller - lks_sumteller)][, names(.SD) := NULL, .SDcols = c("overniv_sumteller", "lks_sumteller")]
  if("sumNEVNER" %in% tncols){
    res <- collapse::add_vars(res,
                              overniv_sumnevner = collapse::fmax(data.table::fifelse(d[["GEOniv"]] == "V", NA_real_, d[["sumNEVNER"]]), g = g),
                              lks_sumnevner = collapse::fsum(data.table::fifelse(d[["GEOniv"]] == "V", d[["sumNEVNER"]], NA_real_), g = g))
    
    res[, let(nevner_diff = overniv_sumnevner - lks_sumnevner)][, names(.SD) := NULL, .SDcols = c("overniv_sumnevner", "lks_sumnevner")]
  } else {
    res[, let(nevner_diff = NA_real_)]
  }
 
  out <- res[overniv < lks_min | overniv > lks_max]
  out[, retning := data.table::fifelse(overniv < lks_min, "under", "over")]
  out[retning == "under", diff := overniv - lks_min]
  out[retning == "over", diff := overniv - lks_max]
  colsrename <- c("overniv", "lks_min", "lks_max")
  data.table::setnames(out, colsrename, paste0(colsrename, "_", val))
  data.table::setcolorder(out, c("kommune", "N_lks"))
  
  n <- collapse::join(out[, .SD, .SDcols = bycols], d[GEOniv == "V", .SD, .SDcols = c(bycols, "spv_tmp")], multiple = T, on = bycols, , verbose = 0, overid = 2)
  n <- unique(n[, n_lks_med_tall := sum(spv_tmp == 0), by = bycols])[, .SD, .SDcols = c(bycols, "n_lks_med_tall")]
  out <- collapse::join(out, n, on = bycols, how = "l", verbose = 0, overid = 2)[n_lks_med_tall > 0]
  
  if(nrow(out) > 0){
    khtools::msg("\n** Se tabell for radene som har gitt utslag")
    View(out, title = "lks_rateutslag")
  } else {
    khtools::msg("\n** Ingen utslag, kommunetallet ligger mellom minste og st\u00f8rste LKS")
  }
}
