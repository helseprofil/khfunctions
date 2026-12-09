# PRODUCTION ----
# 
# update_production_folder <- function(year = getOption("khfunctions.profileyear"), prodfolder = getOption("khfunctions.publication.dir")){
#   prod <- file.path(getOption("kh.paths")$kube$statbank$root, prodfolder)
#   if(!dir.exists(prod)) dir.create(prod)
#   arkiv <- file.path(prod, "arkiv")
#   if(!dir.exists(arkiv)) dir.create(arkiv)
#   orgprodfiles <- list.files(prod, pattern = ".csv")
# 
#   con <- khtools::connect_access(getOption("kh.paths")$database$khelsa)
#   kubestatus_ok <- read_kubestatus(con, year = year)[, filenames := paste0(KUBE_NAVN, "_", DATOTAG_KUBE, ".csv")]
#   alltargetfiles <- kubestatus_ok[, filenames]
#   notwanted <- setdiff(orgprodfiles, alltargetfiles)
#   if(length(notwanted) > 0){
#     khtools::msg("\nFølgende filer finnes i produksjonsmappe, men ikke i kubestatus:", 
#         paste("\n -", notwanted))
#     khtools::msg("\n\nHvis du fortsetter, vil disse flyttes til arkivet.\nAlternativt må du oppdatere datotag i kubestatus.")
#     x <- utils::menu(title = "\n\nVil du flytte disse filene til arkivet og fortsette?",
#                      choices = c("Ja, flytt filene", "Nei, avbryt"))
#     if(x == 2){
#       khtools::msg("\nAvbryter oppdatering av mappe...")
#       return(invisible(NULL))
#     } else {
#       khtools::msg("\nFlytter filer til arkiv")
#       from <- file.path(prod, notwanted)
#       to <- file.path(arkiv, notwanted)
#       fs::file_move(from, to)
#     }
#   }
#   missing <- setdiff(alltargetfiles, orgprodfiles)
#   # Move all notwanted into arkiv
#   # Find all missing in DATERT folder
# }

# GODKJENT ----

#' @title make_godkjent_folder
#' @param profil FHP eller OVP
#' @param geoniv K, F, eller B
#' @param year profilaar
#' @description
#' Generate a new folder with approved friskvik indicator files
#' @export
make_godkjent_folder <- function(profil = c("FHP", "OVP"),
                                 geoniv = c("K", "F", "B"),
                                 year = getOption("khfunctions.profileyear")) {
  if(!requireNamespace("qualcontrol", quietly = TRUE)) {
    stop("Pakken 'qualcontrol' m\u00e5 v\u00e6re installert for \u00e5 kj\u00f8re denne kvalitetskontrollen.", call. = FALSE)
  }
  
  friskvikfile <- INDIKATOR <- DATOTAG_KUBE <- NULL
  
  profil <- match.arg(profil)
  geoniv <- match.arg(geoniv)
  geofull <- switch(geoniv,
                    "F" = "fylke",
                    "K" = "kommune",
                    "B" = "bydel")
  khtools::msg("Finner godkjente filer for", profil, " (", geofull, ") for", year)
  
  con <- khtools::connect_access(getOption("kh.paths")$database$khelsa)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  
  friskvik <- read_friskvik(con, profil, geoniv, year)
  kubestatus <- read_kubestatus(con, year)
  alle <- collapse::join(friskvik, kubestatus, how = "inner", on = "KUBE_NAVN", verbose = 0)
  godkjent_summary_msg(friskvik, alle)
  
  files <- alle[, friskvikfile := paste0(INDIKATOR, "_", DATOTAG_KUBE, ".csv")][["friskvikfile"]]
  if(length(files) < 1) return(message("\nIngen godkjente filer funnet, avbryter"))
  
  paths <- get_godkjent_paths(profil, geofull, year)
  filelist <- godkjent_files_exist(files, paths)
  
  do_godkjent_copy_files(filelist$found, paths)
  if(length(filelist$notfound) > 0) report_godkjent_files_notfound(filelist$notfound, year)
  
  if(utils::packageVersion("qualcontrol") < base::package_version("1.3.8")){
    khtools::msg("\n Installer qualcontrol versjon > 1.3.8 for \u00e5 sjekke filene i godkjentmappen")
    return(invisible(NULL))
  } 

  khtools::msg("\n* SJEKKER FRISKVIKFILER\n\n")
  qualcontrol::check_friskvik(profile = profil, geolevel = geoniv, profileyear = year, save = T)
  tabname <- paste0("FRISKVIKSJEKK_", profil,"_", geoniv)
  if(nrow(.GlobalEnv[[tabname]]) > 0) evaluate_friskviksjekk(tabname = tabname)
}

#' @noRd
evaluate_friskviksjekk <- function(tabname){
  Kube <- ALT_OK <- Friskvik <- NULL
  d <- data.table::copy(.GlobalEnv[[tabname]])
  miss_kube <- d[is.na(Kube), .N]
  if(miss_kube > 0) khtools::msg("\n** Ikke alle kubefiler ble lest inn, feil i funksjonen eller manglende kuber")
  problem <- d[ALT_OK != "Ja", .N]
  if(problem > 0){
    khtools::msg(paste0("\n** Noen av filene har potensielle problemer, se tabell med View(", tabname, ") for detaljer"))
    problem_indikatorer <- d[ALT_OK != "Ja", unique(Friskvik)]
    khtools::msg("\n** Sjekk spesielt f\u00f8lgende indikatorer: ", paste0("\n - ", problem_indikatorer))
  } else {
    khtools::msg("\n** Ingen problemer avdekket")
  }
}

#' @noRd
read_friskvik <- function(con, profil, geoniv, year){
  friskvik_columns <- paste(c("PROFILTYPE", "INDIKATOR", "KUBE_NAVN", "MODUS", "AARGANG"), collapse = ", ")
  friskvik_sql <- paste("SELECT", friskvik_columns, "FROM FRISKVIK WHERE AARGANG =", year, 
                        "AND PROFILTYPE =", paste0("'", profil, "'"),
                        "AND MODUS =", paste0("'", geoniv, "'"))
  friskvik <- data.table::setDT(DBI::dbGetQuery(con, friskvik_sql))
  return(friskvik)
}

#' @noRd
read_kubestatus <- function(con, year){
  kubestatus_columns <- paste0(c("KUBE_NAVN", "DATOTAG_KUBE", "QC_OK"), collapse = ", ")
  kubestatus_table <- paste0("KUBESTATUS_", year)
  kubestatus_sql <- paste("SELECT", kubestatus_columns, "FROM", kubestatus_table, "WHERE QC_OK = '1'")
  kubestatus <- data.table::setDT(DBI::dbGetQuery(con, kubestatus_sql))
  return(kubestatus)
}

#' @noRd
godkjent_summary_msg <- function(friskvik, alle){
  KUBE_NAVN <- NULL
  all <- friskvik[, length(unique(KUBE_NAVN))]
  complete <- alle[, length(unique(KUBE_NAVN))]
  remaining <- all - complete
  message("Per n\u00e5 er ", complete, " av ", all, " kuber godkjent, ", remaining, " kuber gjenst\u00e5r")
}

#' @noRd
get_godkjent_paths <- function(profil, geofull, year){
  batchdate <- SettKHBatchDate()
  base <- file.path(getOption("kh.paths")$kube$friskvik[[tolower(profil)]][[tolower(geofull)]],
                    year)
  paths <- list(from = file.path(base, "csv"),
                to = file.path(base, "GODKJENT", batchdate))
  return(paths)
}

#' @noRd
godkjent_files_exist <- function(files, paths){
  found <- notfound <- character()
  for(file in files){
    fromfile <- file.path(paths$from, file)
    if(fs::file_exists(fromfile)){
      found <- c(found, file)
    } else {
      notfound <- c(notfound, file)
    }
  }
  return(list(found = found, notfound = notfound))
}

#' @noRd
do_godkjent_copy_files <- function(files, paths){
  if(length(files) == 0){
    message("\nIngen friskvikfiler funnet i csv, godkjentmappe ikke opprettet")
    return(invisible(NULL))
  }
  
  fs::dir_create(paths$to)
  message("\nKopierer friskvikfiler fra csv til GODKJENT:\n")
  for(file in files){
    fs::file_copy(file.path(paths$from, file), file.path(paths$to, file), overwrite = T)
    message(" - ", file)
  }
}

#' @noRd
report_godkjent_files_notfound <- function(notfoundfiles, year){
  message("\n********\n\n",
          length(notfoundfiles), " friskvikfiler ikke funnet i csv\n",
          "Sjekk at riktig datotag er lagt inn i KUBESTATUS_", year, "\n",
          "Eventuelt sjekk om friskvikfil er produsert\n",
          paste0(" - ", notfoundfiles, collapse = "\n"), "\n")
}
