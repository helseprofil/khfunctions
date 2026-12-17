.khfunction_config_branch <- "main"
.khfunction_package_branch <- "master"

.onLoad <- function(libname, pkgname) {
  khtools::config_load_package_options(
    package = "khfunctions",
    dynamic_options = list("khfunctions.snutter" = get_snutt_list),
    config_branch = .khfunction_config_branch
  )
  
  invisible(NULL)
}

.onAttach <- function(libname, pkgname){
  khtools::config_check_package_update(package = "khfunctions", 
                                       package_branch = .khfunction_package_branch)
  packageStartupMessage("khfunctions version: ", utils::packageDescription("khfunctions")[["Version"]],
                        "\n\n- Profil\u00e5r: ", getOption("khfunctions.profileyear"),
                        "\n- Geo\u00e5r: ", getOption("khfunctions.geoyear"),
                        "\n- Publikasjonsmappe: ", getOption("khfunctions.publication.dir"))
  check_connection_folders()
  
  options_are_default <- tryCatch(
    khtools::config_package_options_are_default(package = "khfunctions",
                                                dynamic_options = list("khfunctions.snutter" = get_snutt_list),
                                                config_branch = .khfunction_config_branch),
    error = function(e) {
      packageStartupMessage(
        "Kunne ikke kontrollere khfunctions-options mot gjeldende defaults: ", 
        conditionMessage(e) 
      )
      TRUE
    }
  )
  
  if(!options_are_default){
    packageStartupMessage("Options for khfunctions avviker fra gjeldende defaults.")
    if (interactive()) {
      choice <- utils::menu(choices = c("Reset options til gjeldende defaults",
                                        "Behold n\u00e5v\u00e6rende options"),
        title = "Vil du resette options for khfunctions?"
      )
      
      if(identical(choice, 1L)) {
        khtools::config_load_package_options(package = "khfunctions",
                                             dynamic_options = list("khfunctions.snutter" = get_snutt_list),
                                             config_branch = .khfunction_config_branch,
                                             overwrite = TRUE)
        packageStartupMessage("Options for khfunctions er reset til gjeldende defaults.")
      }
    }
  }
  
  invisible(NULL)
}

check_connection_folders <- function(){
  root <- getOption("kh.paths")$root
  db_khelsa <- getOption("kh.paths")$database$khelsa
  
  if(is.null(root) || length(root) != 1L || is.na(root) || !nzchar(root)) {
    stop("Elementet 'root' mangler i option  'kh.paths'.", call. = FALSE)
  }
  
  if(!dir.exists(root)) {
    stop(root, " ikke funnet. Har du tilgang til O:/?", call. = FALSE)
  }
  
  if(is.null(db_khelsa) || length(db_khelsa) != 1L || is.na(db_khelsa) || !nzchar(db_khelsa)) {
    stop("Elementet 'database$khelsa' mangler i option 'kh.paths'.", call. = FALSE)
  }
  
  if(!file.exists(db_khelsa)) {
    stop("KHELSA-databasen ble ikke funnet: ", db_khelsa, call. = FALSE)
  }
  
  invisible(NULL)
}

get_snutt_list <- function() {
  api_url <- paste0("https://api.github.com/repos/helseprofil/backend/git/trees/main?recursive=1")
  raw_root <- paste0("https://raw.githubusercontent.com/helseprofil/backend/refs/heads/main/")
  
  cache_file <- file.path(fs::path_home(),"helseprofil", "khfunctions_snutter_cache.rds")
  req <- httr2::request(api_url) |> httr2::req_timeout(seconds = 10)
  
  # Bruk gitcreds dersom det finnes og credential er tilgjengelig.
  if (requireNamespace("gitcreds", quietly = TRUE)) {
    cred <- tryCatch(gitcreds::gitcreds_get("https://github.com"), error = function(e) NULL)
    if(!is.null(cred) && nzchar(cred$password)){
      req <- httr2::req_auth_bearer_token(req, token = cred$password)
    }
  }
  
  urls <- tryCatch(
    { 
      resp <- httr2::req_perform(req)
      tree <- jsonlite::fromJSON(httr2::resp_body_string(resp))$tree$path
      files <- grep("^snutter/.*\\.R$", tree, value = TRUE)
      
      if(!length(files)) stop("GitHub-responsen inneholdt ingen snutter.", call. = FALSE)
      urls <- sort(unique(paste0(raw_root, files)))
      fs::dir_create(dirname(cache_file))
      saveRDS(object = urls, file = cache_file)
      urls
    },
    error = function(e) {
      if (!file.exists(cache_file)) {
        stop(
          paste0(
            "Kunne ikke hente snuttelisten fra GitHub, ",
            "og det finnes ingen lokal cache.\n",
            "Opprinnelig feil: ",
            conditionMessage(e)
          ),
          call. = FALSE
        )
      }
      
      urls <- readRDS(cache_file)
      if(!is.character(urls) || !length(urls)) {
        stop(
          paste0(
            "Kunne ikke hente snuttelisten fra GitHub, ",
            "og lokal cache er ugyldig.\n",
            "Opprinnelig feil: ",
            conditionMessage(e)
          ),
          call. = FALSE
        )
      }
      
      packageStartupMessage(
        "Kunne ikke oppdatere snuttelisten fra GitHub. Bruker lokal cache."
      )
      
      urls
    }
  )
  
  urls
}
