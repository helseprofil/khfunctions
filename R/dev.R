SetKubeParameters <- function(cube){
  user_args <- list(name = cube,
                     year = getOption("khfunctions.profileyear"),
                     dumps = list(),
                     write = FALSE,
                     ramlimit = NULL,
                     qualcontrol = TRUE)
  parameters <- get_cubeparameters(user_args = user_args)
  assign("user_args", user_args, envir = .GlobalEnv)
  assign("parameters", parameters, envir = .GlobalEnv)
}

SetFilgruppeParameters <- function(filgruppenavn){
  user_args <- list(name = filgruppenavn,
                     write = FALSE,
                     ramlimit = NULL, 
                     dumps = list(), 
                     qualcontrol = TRUE)
  parameters <- get_filegroup_parameters(user_args = user_args)
  assign("user_args", user_args, envir = .GlobalEnv)
  assign("parameters", parameters, envir = .GlobalEnv)
}

# Sammenligne mot et fasitdatasett:

comparefasit <- function(dt, fasit){
  fasitcompare <- data.table::copy(fasit)
  fix_fasit_coltypes(dt, fasitcompare)
  fix_fasit_colorder(dt, fasitcompare)
  fix_fasit_order(dt, fasitcompare)
  rm_fasit_extracolumn(dt, fasitcompare)
  all.equal(dt, fasitcompare, check.attributes = F, check.class = F)
}

# Setter kolonner i fasit i samme rekkefølge som dt
fix_fasit_colorder <- function(dt, comp){
  data.table::setcolorder(comp, names(dt))
}

fix_fasit_coltypes <- function(dt, comp){
  common_cols <- intersect(names(dt), names(comp))
  for(col in common_cols){
    data.table::set(
      comp,
      j = col,
      value = methods::as(comp[[col]], class(dt[[col]])[1])
    )
  }
}

# Setter samme rekkefølge i dt og fasit for sammenligning
fix_fasit_order <- function(dt, comp){
  keyvar <- identify_dimensions(names(dt))
  data.table::setkeyv(dt, keyvar)
  data.table::setkeyv(comp, keyvar)
}

rm_fasit_extracolumn <- function(dt, comp){
  extracol <- setdiff(names(comp), names(dt))
  if(length(extracol)){
    warning(paste("Sletter ekstrakolonner i fasit:", paste(extracol, collapse = ", ")))
    comp[, names(.SD) := NULL, .SDcols = extracol]
  }
}


fg_get_all_read_args <- function(globs = get_global_parameters()){
  FILNAVN <- FORMAT <- DEFAAR <- NULL
  
  orginnleskobl <- data.table::setDT(DBI::dbGetQuery(globs$dbh, paste0("SELECT * FROM ORGINNLESkobl")))
  originalfiler <- data.table::setDT(DBI::dbGetQuery(globs$dbh, paste0("SELECT * FROM ORIGINALFILER WHERE ", gsub("VERSJON", "IBRUK", globs$validdates))))
  innlesing <- data.table::setDT(DBI::dbGetQuery(globs$dbh, paste0("SELECT * FROM INNLESING WHERE ", globs$validdates)))
  
  outcols <- c("KOBLID", "FILID", "FILNAVN", "FORMAT", "DEFAAR", setdiff(names(innlesing), "KOMMENTAR"))
  out <- collapse::join(orginnleskobl, originalfiler, how = "i", on = "FILID", overid = 2, verbose = 0)
  out <- collapse::join(out, innlesing, how = "i", on = c("FILGRUPPE", "DELID"), overid = 2, verbose = 0)
  out <- out[, .SD, .SDcols = outcols]
  out[, let(FILNAVN = gsub("\\\\", "/", FILNAVN))]
  out[, let(filepath = file.path(getOption("kh.paths")$root, FILNAVN), FORMAT = toupper(FORMAT))]
  out[AAR == "<$y>", let(AAR = paste0("<", DEFAAR, ">"))]
  return(out)
}

# Teste dumppunkter
get_all_fg_dumps <- function(fg){
  LagFilgruppe(fg, write = F, 
               dumps = list(RSYNT1pre = "R", RSYNT1post = "R", 
                            RESHAPEpre = "R", RESHAPEpost = "R", 
                            RSYNT2pre = "R", RSYNT2post = "R", 
                            KODEBOKpre = "R", KODEBOKpost = "R", 
                            RSYNT_PRE_FGLAGRINGpre = "R", RSYNT_PRE_FGLAGRINGpost = "R"))
}

get_all_cube_dumps <- function(cube){
  LagKUBE(cube, write = F,
          dumps = list(MOVAVpre = "R", MOVAVpost = "R",
                       SLUTTREDIGERpre = "R", SLUTTREDIGERpost = "R",
                       PRIKKpre = "R", PRIKKpost = "R",
                       RSYNT_POSTPROSESSpre = "R", RSYNT_POSTPROSESSpost = "R"))
}
