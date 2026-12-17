# ============================================================================
# Releasetest av khfunctions-output
#
# Sammenligner output fra dagens khfunctions-kode med tidligere godkjente
# produksjonsfiler.
#
# Historiske forskjeller i rad- og kolonnerekkefølge ignoreres.
# For kuber normaliseres kolonnetypene til Statistikkbank-Parquet-format.
# Eventuelle andre forskjeller registreres som avvik.
#
# Skal kjøres manuelt ved større refaktorering eller før release når
# endringene ikke forventes å påvirke output.
#
# Filgrupper sammenlignes mot RESULTAT$Filgruppe.
# Kuber sammenlignes mot RESULTAT$ALLVIS.
# ============================================================================


# Tester ---------------------------------------------------------------------

fgdir <- "O:/Prosjekt/FHP/PRODUKSJON/PRODUKTER/FILGRUPPER/NYESTE"
kubedir <- "O:/Prosjekt/FHP/PRODUKSJON/PRODUKTER/KUBER/STATBANK/DATERT/parquet"

testtabeller <- list(
  filgruppe = list(
    FORSVARET_OVERVEKT = "FORSVARET_OVERVEKT.parquet",
    FORSVARET_TRENING = "FORSVARET_TRENING.parquet",
    FORSVARET_SVOMMING = "FORSVARET_SVOMMING.parquet",
    DAAR_GK = "DAAR_GK.parquet",
    ENPERSON_NEVNER = "ENPERSON_NEVNER.parquet",
    ENPERSON = "ENPERSON.parquet",
    BARN_SOSIALHJELP = "BARN_SOSIALHJELP.parquet",
    SOSIALHJELP = "SOSIALHJELP.parquet",
    REGNEFERD = "REGNEFERD.parquet",
    LESEFERD = "LESEFERD.parquet",
    KPR = "KPR.parquet",
    GJELD = "GJELD.parquet",
    NEET = "NEET.parquet",
    ALKOHOL_UNGDATA = "ALKOHOL_UNGDATA.parquet",
    ENSOMHET_UNGDATA = "ENSOMHET_UNGDATA.parquet",
    FORTROLIGVENN_UNGDATA = "FORTROLIGVENN_UNGDATA.parquet",
    FRITIDSORG_10aar_UNGDATA = "FRITIDSORG_10aar_UNGDATA.parquet",
    LIVSKVALITET_UNGDATA = "LIVSKVALITET_UNGDATA.parquet",
    NIKOTIN_UNGDATA = "NIKOTIN_UNGDATA.parquet",
    FRUKT_GRONT_UNGDATA = "FRUKT_GRONT_UNGDATA.parquet",
    ENERGIDRIKK_UNGDATA = "ENERGIDRIKK_UNGDATA.parquet",
    VENNER_UTEINNE_UNGDATA = "VENNER_UTEINNE_UNGDATA.parquet",
    BEF_GKny = "BEF_GKny.parquet",
    SYSVAK = "SYSVAK.parquet"
  ),
  
  kube = list(
    FORSVARET_OVERVEKT_1 = "FORSVARET_OVERVEKT_1_2026-11-06-10-57.parquet",
    FORSVARET_SVOMMING_3 = "FORSVARET_SVOMMING_3_2026-10-30-11-08.parquet",
    FORSVARET_TRENING_1 = "FORSVARET_TRENING_1_2026-10-30-09-45.parquet",
    ENPERSON = "ENPERSON_2026-11-27-11-46.parquet",
    BARN_SOSIALHJELP_1 = "BARN_SOSIALHJELP_1_2026-11-24-13-38.parquet",
    ENERGIDRIKK_UNGDATA_VGO = "ENERGIDRIKK_UNGDATA_VGO_2026-11-24-11-06.parquet",
    FRUKT_GRONT_UNGDATA_VGO = "FRUKT_GRONT_UNGDATA_VGO_2026-11-24-11-05.parquet",
    REGELBRUDD_UNGDATA = "REGELBRUDD_UNGDATA_2026-11-24-10-46.parquet",
    VENNER_UTEINNE_UNGDATA = "VENNER_UTEINNE_UNGDATA_2026-11-24-09-26.parquet",
    SOSIALHJELP_1 = "SOSIALHJELP_1_2026-11-16-12-54.parquet",
    ALKOHOL_UNGDATA = "ALKOHOL_UNGDATA_2026-11-23-12-36.parquet",
    FRUKT_GRONT_UNGDATA = "FRUKT_GRONT_UNGDATA_2026-11-17-14-47.parquet",
    DAAR_1 = "DAAR_1_2026-12-01-12-45.parquet",
    KREFT_10 = "KREFT_10_2026-11-23-14-08.parquet",
    DAAR_trafikkulykker_5 = "DAAR_trafikkulykker_5_2026-12-01-14-44.parquet",
    DAAR_selvmord_5 = "DAAR_selvmord_5_2026-12-01-14-40.parquet",
    ENPERSON = "ENPERSON_2026-11-27-11-46.parquet",
    BEFOLK_GK = "BEFOLK_GK_2026-12-08-09-14.parquet",
    SYSVAK_1 = "SYSVAK_1_2026-09-16-15-17.parquet",
    DRIKKEVANN = "DRIKKEVANN_2026-12-15-15-16",
    LUFT_2_5_PWC = "LUFT_2_5_PWC_2026-12-14-14-03"
  )
)

resultater <- data.table::data.table(
  type = character(),
  navn = character(),
  fasit = character(),
  identisk = logical(),
  forskjell = character()
)

# Kjør tester ----------------------------------------------------------------
for(type in names(testtabeller)) {
  
  cases <- testtabeller[[type]]
  fasit_dir <- if (type == "filgruppe") {
    fgdir
  } else if (type == "kube") {
    kubedir
  } else {
    stop("Ukjent type: ", type, call. = FALSE)
  }
  
  for (navn in names(cases)) {
    
    fasitfil <- cases[[navn]]
    fasit_path <- file.path(fasit_dir, fasitfil)
    
    cat(
      "\n",
      type,
      ": ",
      navn,
      "\n",
      sep = ""
    )
    
    identisk <- FALSE
    forskjell <- NA_character_
    if (exists("RESULTAT", envir = .GlobalEnv, inherits = FALSE)) {
      rm(list = "RESULTAT", envir = .GlobalEnv)
    }
    
    tryCatch(
      {
        if (!file.exists(fasit_path)) {
          stop("Fasitfil finnes ikke: ", fasit_path, call. = FALSE)
        }
          
        fasit <- khtools::read_pq(fasit_path)
          
        if (type == "filgruppe") {
          LagFilgruppe(navn, write = FALSE, qualcontrol = FALSE)
          resultat <- RESULTAT$Filgruppe
          } else {
            LagKUBE(navn, write = FALSE, qualcontrol = FALSE)
            resultat <- RESULTAT$ALLVIS
          }
        
        if (is.null(resultat)) {
          stop("Produksjonskjøringen returnerte NULL.", call. = FALSE)
        }
          
        dims <- intersect(
          c(getOption("kh.dim.standard"),
            getOption("kh.dim.interval"),
            getOption("kh.dim.tab")
          ), names(resultat)
        )
          
        if(type == "kube"){
          values <- setdiff(names(resultat), c(dims, "SPVFLAGG"))
          
          for (col in dims) {
            if (!is.character(resultat[[col]])) {
              data.table::set(resultat, 
                              j = col, 
                              value = as.character(resultat[[col]]))
            }
          }
          
          for (col in values) {
            if (!is.double(resultat[[col]])) {
              data.table::set(resultat, 
                              j = col, 
                              value = as.double(resultat[[col]]))
            }
          }
          
          if ("SPVFLAGG" %in% names(resultat)) {
            if(!is.integer(resultat[["SPVFLAGG"]])){
              data.table::set(resultat, 
                              j = "SPVFLAGG", 
                              value = as.integer(resultat[["SPVFLAGG"]]))
            }
          }
        }
        # Historiske filer kan ha annen kolonnerekkefølge
        if(setequal(names(resultat), names(fasit)) &&
          !identical(names(resultat), names(fasit))
        ) {
          data.table::setcolorder(fasit, names(resultat))
        }
        
        # Historiske filer kan ha annen radrekkefølge
        if (length(dims) && all(dims %in% names(fasit))) {
          data.table::setorderv(resultat, dims)
          data.table::setorderv(fasit, dims)
        }
        
        sammenligning <- all.equal(resultat, fasit)
        identisk <- isTRUE(sammenligning)
        
        if (!identisk) {
          forskjell <- paste(sammenligning, collapse = ", ")
        }
        
      },
        error = function(e) {
          
          # NYTT: Registrer alle feil og fortsett til neste test
          identisk <<- FALSE
          forskjell <<- paste0(
            "Kjøring/sammenligning feilet: ",
            conditionMessage(e)
          )
    }
  )
    
    resultater <- data.table::rbindlist(
      list(
        resultater,
        data.table::data.table(
          type = type,
          navn = navn,
          fasit = fasitfil,
          identisk = identisk,
          forskjell = forskjell
        )
      ),
      use.names = TRUE,
      fill = TRUE
    )
    
    if (identisk) {
      cat("IDENTISK\n")
    } else {
      cat("AVVIK\n")
    }
    
    rm(list = intersect(
      c("fasit", "resultat", "sammenligning"),
      ls(envir = environment(), all.names = TRUE)
    ))
    
    if (exists("RESULTAT", envir = .GlobalEnv, inherits = FALSE)) {
      rm(list = "RESULTAT", envir = .GlobalEnv)
    }
    
    invisible(gc())
  }
}


# Oppsummering ---------------------------------------------------------------

n_identiske <- resultater[identisk == TRUE, .N]
n_totalt <- nrow(resultater)

cat(
  "\n",
  n_identiske,
  "/",
  n_totalt,
  " identiske\n",
  sep = ""
)

print(
  resultater[
    ,
    .(
      type,
      navn,
      fasit,
      identisk,
      forskjell
    )
  ]
)

# Legge til kommentarkolonne og lagre output
resultater[, let(godkjent = identisk, kommentar = NA_character_)]
output_dir <- "tools/release_results"
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
version <- read.dcf("DESCRIPTION", fields = "Version")[1L, 1L]

data.table::fwrite(
  resultater,
  paste0("tools/release_results/khfunctions_",
         version, "_", SettKHBatchDate(), ".csv"),
  sep = ";",
  na = ""
)

# Eventuelle avvik kan nå sjekkes og dokumenteres i CSV-filen dersom de er forventet/riktig
# godkjent kan da settes til TRUE