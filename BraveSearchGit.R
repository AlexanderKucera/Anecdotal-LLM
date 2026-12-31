# ==============================================================================
# BRAVE SEARCH COLLECTION AND METADATA-SCREENING PIPELINE
# ==============================================================================
#
# Purpose:
#   Retrieve web results concerning cocaine-trafficking movements involving
#   European cities, preserve query provenance, deduplicate URLs, and conduct
#   an auditable metadata-level relevance screen.
#
# Primary downstream output:
#   brave_results_deduplicated.csv
#
# Important:
#   1. Store the Brave API key in .Renviron:
#
#        BRAVE_API_KEY="your_api_key_here"
#
#   2. Restart R after editing .Renviron.
#
#   3. The metadata screen reduces obvious noise. It is not a substitute for
#      full-text document screening by the downstream Ollama pipeline.
#
# ==============================================================================


# ==============================================================================
# 1. PACKAGES
# ==============================================================================

required_packages <- c(
  "httr2",
  "jsonlite",
  "dplyr",
  "purrr",
  "readr",
  "stringr",
  "tibble",
  "tidyr",
  "digest"
)

missing_packages <- required_packages[
  !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
]

if (length(missing_packages) > 0) {
  install.packages(missing_packages)
}

suppressPackageStartupMessages({
  library(httr2)
  library(jsonlite)
  library(dplyr)
  library(purrr)
  library(readr)
  library(stringr)
  library(tibble)
  library(tidyr)
  library(digest)
})


# ==============================================================================
# 2. CONFIGURATION
# ==============================================================================

config <- list(
  # Brave endpoint
  brave_endpoint = "https://api.search.brave.com/res/v1/web/search",
  
  # Output location
  output_dir = "brave_search_output",
  
  # Brave Search generally accepts up to 20 results per request.
  results_per_page = 20L,
  
  # Number of result pages requested per query.
  #
  # Increase cautiously because each page is a separate API request.
  pages_per_query = 3L,
  
  # Delay between successful requests.
  request_delay_seconds = 1.10,
  
  # Retry settings for transient failures.
  maximum_retries = 5L,
  initial_retry_delay_seconds = 2,
  
  # Search settings.
  search_language = "en",
  safesearch = "off",
  freshness = NULL,
  
  # Run mode:
  #   "test"       = first five active queries
  #   "pilot"      = first twenty active queries
  #   "production" = all active queries
  run_mode = "production",
  
  # If TRUE, search results from previous partial executions are reused.
  resume = TRUE,
  
  # Minimum metadata priority score for the strict downstream output.
  strict_score_threshold = 4L,
  
  # Write a broader output as the primary downstream input.
  #
  # TRUE is recommended because metadata snippets can be incomplete. The
  # downstream full-text city screen remains the final eligibility decision.
  use_broad_output_for_downstream = TRUE,
  
  # Stop after this proportion of requests fail.
  maximum_failure_proportion = 0.30,
  
  # Query-string parameters known primarily to be tracking parameters.
  tracking_parameters = c(
    "utm_source",
    "utm_medium",
    "utm_campaign",
    "utm_term",
    "utm_content",
    "utm_id",
    "gclid",
    "dclid",
    "fbclid",
    "mc_cid",
    "mc_eid",
    "msclkid",
    "ref",
    "ref_src",
    "source"
  )
)

dir.create(
  config$output_dir,
  recursive = TRUE,
  showWarnings = FALSE
)


# ==============================================================================
# 3. API-KEY VALIDATION
# ==============================================================================

brave_api_key <- Sys.getenv("BRAVE_API_KEY")

if (!nzchar(brave_api_key)) {
  stop(
    paste0(
      "BRAVE_API_KEY was not found. Add it to .Renviron as:\n\n",
      'BRAVE_API_KEY="your_api_key_here"\n\n',
      "Then restart R and run the script again."
    ),
    call. = FALSE
  )
}


# ==============================================================================
# 4. QUERY DEFINITIONS
# ==============================================================================
#
# Design principles:
#
#   - Include cocaine explicitly.
#   - Include movement, logistics, seizure, or investigation terminology.
#   - Avoid relying on the word "Europe".
#   - Use separate queries rather than excessively complicated Boolean strings.
#   - Include multilingual searches for locally reported incidents.
#   - Include official-source searches.
#   - Use negative travel terms conservatively.
#
# The city requirement is enforced by full-text screening downstream. Search
# queries help discover relevant documents but cannot prove city eligibility.
#
# ==============================================================================

travel_exclusions <- paste(
  "-tourism",
  "-tourist",
  "-holiday",
  "-vacation",
  "-itinerary",
  "-hotel",
  "-hostel",
  "-restaurant",
  "-\"things to do\"",
  "-tripadvisor"
)


# ------------------------------------------------------------------------------
# 4.1 General English searches
# ------------------------------------------------------------------------------

english_queries <- tribble(
  ~query_id, ~theme, ~language, ~region_id, ~query_core,
  
  "EN001", "route_movement", "English", "EU_GENERAL",
  "\"cocaine was transported from\" police seizure",
  
  "EN002", "route_movement", "English", "EU_GENERAL",
  "\"cocaine was transported to\" police seizure",
  
  "EN003", "route_movement", "English", "EU_GENERAL",
  "\"cocaine was smuggled from\" customs investigation",
  
  "EN004", "route_movement", "English", "EU_GENERAL",
  "\"cocaine was smuggled to\" customs investigation",
  
  "EN005", "route_movement", "English", "EU_GENERAL",
  "\"cocaine transported between\" police",
  
  "EN006", "route_movement", "English", "EU_GENERAL",
  "\"cocaine route\" police customs city",
  
  "EN007", "onward_distribution", "English", "EU_GENERAL",
  "\"onward distribution\" cocaine police",
  
  "EN008", "onward_distribution", "English", "EU_GENERAL",
  "\"transported inland\" cocaine customs",
  
  "EN009", "onward_distribution", "English", "EU_GENERAL",
  "\"moved inland\" cocaine seizure",
  
  "EN010", "distribution_network", "English", "EU_GENERAL",
  "\"cocaine distribution network\" police cities",
  
  "EN011", "distribution_network", "English", "EU_GENERAL",
  "\"cocaine trafficking network\" \"multiple cities\"",
  
  "EN012", "distribution_network", "English", "EU_GENERAL",
  "\"cocaine distribution\" city police arrested",
  
  "EN013", "logistics", "English", "EU_GENERAL",
  "\"cocaine warehouse\" trucks police",
  
  "EN014", "logistics", "English", "EU_GENERAL",
  "\"cocaine storage\" distribution police",
  
  "EN015", "logistics", "English", "EU_GENERAL",
  "\"cocaine depot\" police investigation",
  
  "EN016", "road_transport", "English", "EU_GENERAL",
  "\"cocaine\" lorry transported arrested",
  
  "EN017", "road_transport", "English", "EU_GENERAL",
  "\"cocaine\" truck route police",
  
  "EN018", "road_transport", "English", "EU_GENERAL",
  "\"cocaine\" haulage company police",
  
  "EN019", "rail_transport", "English", "EU_GENERAL",
  "\"cocaine\" train transported police",
  
  "EN020", "rail_transport", "English", "EU_GENERAL",
  "\"cocaine\" rail freight customs",
  
  "EN021", "air_transport", "English", "EU_GENERAL",
  "\"cocaine courier\" airport destination arrested",
  
  "EN022", "air_transport", "English", "EU_GENERAL",
  "\"cocaine shipment\" airport customs city",
  
  "EN023", "maritime_transport", "English", "EU_GENERAL",
  "\"cocaine shipment\" port customs destination",
  
  "EN024", "maritime_transport", "English", "EU_GENERAL",
  "\"cocaine container\" port transported inland",
  
  "EN025", "maritime_transport", "English", "EU_GENERAL",
  "\"cocaine seized\" port onward distribution",
  
  "EN026", "investigation", "English", "EU_GENERAL",
  "\"cocaine trafficking\" raids cities prosecutor",
  
  "EN027", "investigation", "English", "EU_GENERAL",
  "\"cocaine trafficking trial\" transport route",
  
  "EN028", "investigation", "English", "EU_GENERAL",
  "\"cocaine network\" police operation cities",
  
  "EN029", "encrypted_networks", "English", "EU_GENERAL",
  "\"cocaine trafficking\" EncroChat cities",
  
  "EN030", "encrypted_networks", "English", "EU_GENERAL",
  "\"cocaine distribution\" Sky ECC police"
) |>
  mutate(
    query = str_squish(paste(query_core, travel_exclusions))
  )


# ------------------------------------------------------------------------------
# 4.2 Local-language searches
# ------------------------------------------------------------------------------

local_language_queries <- tribble(
  ~query_id, ~theme, ~language, ~region_id, ~query,
  
  # Dutch
  "NL001", "route_movement", "Dutch", "NETHERLANDS",
  "\"cocaïne vervoerd van\" politie inbeslagname",
  
  "NL002", "onward_distribution", "Dutch", "NETHERLANDS",
  "\"cocaïne\" \"vervoerd naar\" politie",
  
  "NL003", "logistics", "Dutch", "NETHERLANDS",
  "\"cocaïneopslag\" politie distributie",
  
  "NL004", "road_transport", "Dutch", "NETHERLANDS",
  "\"cocaïne\" vrachtwagen aangehouden",
  
  # French
  "FR001", "route_movement", "French", "FRANCE_BELGIUM",
  "\"cocaïne transportée de\" police saisie",
  
  "FR002", "route_movement", "French", "FRANCE_BELGIUM",
  "\"cocaïne transportée vers\" police saisie",
  
  "FR003", "distribution_network", "French", "FRANCE_BELGIUM",
  "\"réseau de distribution de cocaïne\" police villes",
  
  "FR004", "logistics", "French", "FRANCE_BELGIUM",
  "\"stockage de cocaïne\" police enquête",
  
  # Spanish
  "ES001", "route_movement", "Spanish", "SPAIN",
  "\"cocaína transportada desde\" policía incautación",
  
  "ES002", "route_movement", "Spanish", "SPAIN",
  "\"cocaína transportada a\" policía incautación",
  
  "ES003", "distribution_network", "Spanish", "SPAIN",
  "\"red de distribución de cocaína\" policía ciudades",
  
  "ES004", "road_transport", "Spanish", "SPAIN",
  "\"cocaína\" camión transportada detenido",
  
  # Portuguese
  "PT001", "route_movement", "Portuguese", "PORTUGAL",
  "\"cocaína transportada de\" polícia apreensão",
  
  "PT002", "route_movement", "Portuguese", "PORTUGAL",
  "\"cocaína transportada para\" polícia apreensão",
  
  "PT003", "distribution_network", "Portuguese", "PORTUGAL",
  "\"rede de distribuição de cocaína\" polícia cidades",
  
  "PT004", "logistics", "Portuguese", "PORTUGAL",
  "\"armazenamento de cocaína\" polícia investigação",
  
  # German
  "DE001", "route_movement", "German", "GERMANY_AUSTRIA",
  "\"Kokain transportiert von\" Polizei beschlagnahmt",
  
  "DE002", "route_movement", "German", "GERMANY_AUSTRIA",
  "\"Kokain transportiert nach\" Polizei beschlagnahmt",
  
  "DE003", "distribution_network", "German", "GERMANY_AUSTRIA",
  "\"Kokain-Verteilernetz\" Polizei Städte",
  
  "DE004", "road_transport", "German", "GERMANY_AUSTRIA",
  "\"Kokain\" Lastwagen Polizei festgenommen",
  
  # Italian
  "IT001", "route_movement", "Italian", "ITALY",
  "\"cocaina trasportata da\" polizia sequestro",
  
  "IT002", "route_movement", "Italian", "ITALY",
  "\"cocaina trasportata a\" polizia sequestro",
  
  "IT003", "distribution_network", "Italian", "ITALY",
  "\"rete di distribuzione della cocaina\" polizia città",
  
  "IT004", "logistics", "Italian", "ITALY",
  "\"deposito di cocaina\" polizia indagine",
  
  # Polish
  "PL001", "route_movement", "Polish", "POLAND",
  "\"kokaina transportowana z\" policja przejęcie",
  
  "PL002", "route_movement", "Polish", "POLAND",
  "\"kokaina transportowana do\" policja przejęcie",
  
  "PL003", "distribution_network", "Polish", "POLAND",
  "\"sieć dystrybucji kokainy\" policja miasta",
  
  "PL004", "road_transport", "Polish", "POLAND",
  "\"kokaina\" ciężarówka policja zatrzymany",
  
  # Romanian
  "RO001", "route_movement", "Romanian", "ROMANIA",
  "\"cocaină transportată din\" poliția captură",
  
  "RO002", "route_movement", "Romanian", "ROMANIA",
  "\"cocaină transportată la\" poliția captură",
  
  "RO003", "distribution_network", "Romanian", "ROMANIA",
  "\"rețea de distribuție a cocainei\" poliția orașe",
  
  # Swedish
  "SE001", "route_movement", "Swedish", "SWEDEN",
  "\"kokain transporterades från\" polis beslag",
  
  "SE002", "route_movement", "Swedish", "SWEDEN",
  "\"kokain transporterades till\" polis beslag"
)


# ------------------------------------------------------------------------------
# 4.3 Official and institutional source searches
# ------------------------------------------------------------------------------

official_queries <- tribble(
  ~query_id, ~theme, ~language, ~region_id, ~query,
  
  "OF001", "official_europol", "English", "EUROPOL",
  "site:europol.europa.eu cocaine transported cities",
  
  "OF002", "official_europol", "English", "EUROPOL",
  "site:europol.europa.eu cocaine distribution network cities",
  
  "OF003", "official_europol", "English", "EUROPOL",
  "site:europol.europa.eu cocaine trafficking route arrests",
  
  "OF004", "official_eurojust", "English", "EUROJUST",
  "site:eurojust.europa.eu cocaine transported cities",
  
  "OF005", "official_eurojust", "English", "EUROJUST",
  "site:eurojust.europa.eu cocaine distribution network cities",
  
  "OF006", "official_interpol", "English", "INTERPOL",
  "site:interpol.int cocaine trafficking Europe cities",
  
  "OF007", "official_emcdda", "English", "EUDA",
  "site:euda.europa.eu cocaine trafficking ports distribution",
  
  "OF008", "official_uk", "English", "UNITED_KINGDOM",
  "site:nationalcrimeagency.gov.uk cocaine transported city",
  
  "OF009", "official_uk", "English", "UNITED_KINGDOM",
  "site:gov.uk cocaine trafficking transported court",
  
  "OF010", "official_netherlands", "Dutch", "NETHERLANDS",
  "site:politie.nl cocaïne vervoerd politie",
  
  "OF011", "official_netherlands", "Dutch", "NETHERLANDS",
  "site:om.nl cocaïne transport rechtbank",
  
  "OF012", "official_belgium", "Dutch", "BELGIUM",
  "site:police.be cocaïne transport politie",
  
  "OF013", "official_france", "French", "FRANCE",
  "site:interieur.gouv.fr cocaïne transportée police",
  
  "OF014", "official_spain", "Spanish", "SPAIN",
  "site:policia.es cocaína transportada ciudades",
  
  "OF015", "official_spain", "Spanish", "SPAIN",
  "site:guardiacivil.es cocaína transportada incautación",
  
  "OF016", "official_portugal", "Portuguese", "PORTUGAL",
  "site:policiajudiciaria.pt cocaína transportada polícia",
  
  "OF017", "official_germany", "German", "GERMANY",
  "site:bundeskriminalamt.de Kokain transportiert",
  
  "OF018", "official_italy", "Italian", "ITALY",
  "site:poliziadistato.it cocaina trasportata",
  
  "OF019", "official_ireland", "English", "IRELAND",
  "site:garda.ie cocaine transported arrested",
  
  "OF020", "official_sweden", "Swedish", "SWEDEN",
  "site:polisen.se kokain transporterades"
)


# ------------------------------------------------------------------------------
# 4.4 Combine and validate all query sets
# ------------------------------------------------------------------------------

queries <- bind_rows(
  english_queries |>
    select(query_id, theme, language, region_id, query),
  
  local_language_queries |>
    select(query_id, theme, language, region_id, query),
  
  official_queries |>
    select(query_id, theme, language, region_id, query)
) |>
  mutate(
    query_id = as.character(query_id),
    theme = as.character(theme),
    language = as.character(language),
    region_id = as.character(region_id),
    query = str_squish(as.character(query)),
    active = TRUE
  ) |>
  distinct(query_id, .keep_all = TRUE)


if (anyDuplicated(queries$query_id) > 0) {
  stop("Duplicate query IDs were found.", call. = FALSE)
}

if (any(!nzchar(queries$query))) {
  stop("At least one query is empty.", call. = FALSE)
}


# Apply selected run mode.

queries_to_run <- queries |>
  filter(active)

if (identical(config$run_mode, "test")) {
  queries_to_run <- queries_to_run |>
    slice_head(n = 5)
} else if (identical(config$run_mode, "pilot")) {
  queries_to_run <- queries_to_run |>
    slice_head(n = 20)
} else if (!identical(config$run_mode, "production")) {
  stop(
    "config$run_mode must be 'test', 'pilot', or 'production'.",
    call. = FALSE
  )
}

message(
  "Run mode: ", config$run_mode,
  "\nQueries selected: ", nrow(queries_to_run),
  "\nMaximum API requests: ",
  nrow(queries_to_run) * config$pages_per_query
)

write_csv(
  queries_to_run,
  file.path(config$output_dir, "queries_executed.csv"),
  na = ""
)


# ==============================================================================
# 5. HELPER FUNCTIONS
# ==============================================================================

`%||%` <- function(x, y) {
  if (is.null(x) || length(x) == 0 || all(is.na(x))) y else x
}


collapse_unique <- function(x, separator = " | ") {
  values <- x |>
    as.character() |>
    str_squish()
  
  values <- values[
    !is.na(values) &
      nzchar(values) &
      values != "NA"
  ]
  
  values <- sort(unique(values))
  
  if (length(values) == 0) {
    return(NA_character_)
  }
  
  paste(values, collapse = separator)
}


safe_min_integer <- function(x) {
  x <- suppressWarnings(as.integer(x))
  x <- x[!is.na(x)]
  
  if (length(x) == 0) {
    return(NA_integer_)
  }
  
  min(x)
}


safe_max_numeric <- function(x) {
  x <- suppressWarnings(as.numeric(x))
  x <- x[!is.na(x)]
  
  if (length(x) == 0) {
    return(NA_real_)
  }
  
  max(x)
}


extract_domain <- function(url) {
  url <- as.character(url)
  
  domain <- url |>
    str_remove(regex("^https?://", ignore_case = TRUE)) |>
    str_remove(regex("^www\\.", ignore_case = TRUE)) |>
    str_remove("[/:?#].*$") |>
    str_to_lower()
  
  domain[!nzchar(domain)] <- NA_character_
  domain
}


is_official_domain <- function(domain) {
  official_pattern <- regex(
    paste(
      c(
        "\\.gov\\.",
        "\\.gouv\\.",
        "\\.gv\\.",
        "\\.police\\.",
        "\\.polizei\\.",
        "\\.europa\\.eu$",
        "europol\\.europa\\.eu$",
        "eurojust\\.europa\\.eu$",
        "interpol\\.int$",
        "euda\\.europa\\.eu$",
        "nationalcrimeagency\\.gov\\.uk$",
        "gov\\.uk$",
        "garda\\.ie$",
        "politie\\.nl$",
        "police\\.be$",
        "policia\\.es$",
        "guardiacivil\\.es$",
        "policiajudiciaria\\.pt$",
        "bundeskriminalamt\\.de$",
        "poliziadistato\\.it$",
        "polisen\\.se$"
      ),
      collapse = "|"
    ),
    ignore_case = TRUE
  )
  
  if_else(
    is.na(domain),
    FALSE,
    str_detect(domain, official_pattern)
  )
}


# ------------------------------------------------------------------------------
# URL normalization
# ------------------------------------------------------------------------------
#
# Unlike deleting everything following "?", this function removes only known
# tracking parameters and retains parameters that may identify the actual page.
#
# The implementation avoids requiring another URL-manipulation package.
# ------------------------------------------------------------------------------

normalize_query_string <- function(query_string, tracking_parameters) {
  if (
    is.na(query_string) ||
    !nzchar(query_string)
  ) {
    return("")
  }
  
  components <- unlist(str_split(query_string, "&"), use.names = FALSE)
  
  if (length(components) == 0) {
    return("")
  }
  
  parameter_names <- components |>
    str_extract("^[^=]+") |>
    URLdecode() |>
    str_to_lower()
  
  keep <- !parameter_names %in% str_to_lower(tracking_parameters)
  components <- components[keep]
  
  if (length(components) == 0) {
    return("")
  }
  
  components <- sort(unique(components))
  paste(components, collapse = "&")
}


normalize_one_url <- function(url, tracking_parameters) {
  if (is.na(url) || !nzchar(str_squish(url))) {
    return(NA_character_)
  }
  
  cleaned <- url |>
    str_squish() |>
    str_remove("#.*$")
  
  matched <- str_match(
    cleaned,
    regex(
      "^(https?)://([^/?#]+)([^?#]*)(?:\\?([^#]*))?$",
      ignore_case = TRUE
    )
  )
  
  if (all(is.na(matched))) {
    return(str_to_lower(cleaned))
  }
  
  scheme <- str_to_lower(matched[, 2])
  host <- str_to_lower(matched[, 3]) |>
    str_remove("^www\\.")
  
  path <- matched[, 4] %||% ""
  query_string <- matched[, 5] %||% ""
  
  path <- if_else(
    is.na(path) | !nzchar(path),
    "/",
    path
  )
  
  # Remove repeated slashes and trailing slash, except for the root path.
  path <- str_replace_all(path, "/{2,}", "/")
  
  if (path != "/") {
    path <- str_remove(path, "/+$")
  }
  
  cleaned_query <- normalize_query_string(
    query_string,
    tracking_parameters
  )
  
  normalized <- paste0(scheme, "://", host, path)
  
  if (nzchar(cleaned_query)) {
    normalized <- paste0(normalized, "?", cleaned_query)
  }
  
  normalized
}


normalize_url <- function(url, tracking_parameters) {
  vapply(
    url,
    normalize_one_url,
    character(1),
    tracking_parameters = tracking_parameters,
    USE.NAMES = FALSE
  )
}


# ------------------------------------------------------------------------------
# Safe JSON extraction
# ------------------------------------------------------------------------------

parse_brave_results <- function(response_body) {
  web_results <- response_body$web$results
  
  if (is.null(web_results) || length(web_results) == 0) {
    return(tibble())
  }
  
  map_dfr(
    web_results,
    function(item) {
      tibble(
        title = as.character(item$title %||% NA_character_),
        url = as.character(item$url %||% NA_character_),
        description = as.character(
          item$description %||% NA_character_
        ),
        page_age = as.character(item$page_age %||% NA_character_),
        profile_long_name = as.character(
          item$profile$long_name %||% NA_character_
        ),
        profile_url = as.character(
          item$profile$url %||% NA_character_
        )
      )
    }
  )
}


# ==============================================================================
# 6. BRAVE API REQUEST FUNCTION
# ==============================================================================

search_brave_page <- function(
    query,
    page_number,
    query_metadata,
    api_key,
    config
) {
  offset <- as.integer(
    (page_number - 1L) * config$results_per_page
  )
  
  retry_number <- 0L
  
  repeat {
    retry_number <- retry_number + 1L
    
    request <- request(config$brave_endpoint) |>
      req_headers(
        Accept = "application/json",
        `Accept-Encoding` = "gzip",
        `X-Subscription-Token` = api_key
      ) |>
      req_url_query(
        q = query,
        count = config$results_per_page,
        offset = offset,
        search_lang = config$search_language,
        safesearch = config$safesearch,
        spellcheck = 1
      ) |>
      req_timeout(seconds = 45)
    
    if (!is.null(config$freshness)) {
      request <- request |>
        req_url_query(freshness = config$freshness)
    }
    
    result <- tryCatch(
      {
        response <- req_perform(request)
        status <- resp_status(response)
        
        if (status >= 200 && status < 300) {
          body <- resp_body_json(
            response,
            simplifyVector = FALSE
          )
          
          parsed <- parse_brave_results(body)
          
          if (nrow(parsed) == 0) {
            return(tibble())
          }
          
          parsed |>
            mutate(
              query_id = query_metadata$query_id,
              theme = query_metadata$theme,
              language = query_metadata$language,
              region_id = query_metadata$region_id,
              matched_query = query,
              result_page = as.integer(page_number),
              page_rank = row_number(),
              rank = as.integer(offset + row_number()),
              retrieved_at_utc = format(
                Sys.time(),
                tz = "UTC",
                usetz = TRUE
              ),
              request_status = status,
              .before = 1
            )
        } else {
          structure(
            list(
              status = status,
              message = resp_body_string(response)
            ),
            class = "brave_http_error"
          )
        }
      },
      error = function(e) {
        structure(
          list(
            status = NA_integer_,
            message = conditionMessage(e)
          ),
          class = "brave_http_error"
        )
      }
    )
    
    if (!inherits(result, "brave_http_error")) {
      Sys.sleep(config$request_delay_seconds)
      return(result)
    }
    
    status <- result$status
    retryable <- is.na(status) || status %in% c(
      408L,
      425L,
      429L,
      500L,
      502L,
      503L,
      504L
    )
    
    if (
      !retryable ||
      retry_number >= config$maximum_retries
    ) {
      stop(
        paste0(
          "Brave request failed. Query: ",
          query_metadata$query_id,
          "; page: ",
          page_number,
          "; status: ",
          status %||% "unknown",
          "; message: ",
          str_trunc(result$message %||% "Unknown error", 500)
        ),
        call. = FALSE
      )
    }
    
    retry_delay <- config$initial_retry_delay_seconds *
      (2 ^ (retry_number - 1L)) +
      runif(1, 0, 1)
    
    message(
      "Retrying ", query_metadata$query_id,
      ", page ", page_number,
      " after ", round(retry_delay, 1),
      " seconds. HTTP status: ",
      status %||% "unknown"
    )
    
    Sys.sleep(retry_delay)
  }
}


# ==============================================================================
# 7. RESUMABLE QUERY EXECUTION
# ==============================================================================

raw_results_file <- file.path(
  config$output_dir,
  "brave_results_raw.csv"
)

request_log_file <- file.path(
  config$output_dir,
  "brave_request_log.csv"
)


if (
  config$resume &&
  file.exists(raw_results_file)
) {
  existing_raw_results <- read_csv(
    raw_results_file,
    show_col_types = FALSE,
    progress = FALSE
  )
} else {
  existing_raw_results <- tibble()
}


if (
  config$resume &&
  file.exists(request_log_file)
) {
  request_log <- read_csv(
    request_log_file,
    show_col_types = FALSE,
    progress = FALSE
  )
} else {
  request_log <- tibble(
    query_id = character(),
    result_page = integer(),
    status = character(),
    rows_returned = integer(),
    message = character(),
    attempted_at_utc = character()
  )
}


successful_requests <- request_log |>
  filter(status == "success") |>
  transmute(
    query_id = as.character(query_id),
    result_page = as.integer(result_page)
  ) |>
  distinct()


request_grid <- tidyr::crossing(
  query_id = queries_to_run$query_id,
  result_page = seq_len(config$pages_per_query)
) |>
  left_join(
    queries_to_run,
    by = "query_id"
  )


if (nrow(successful_requests) > 0) {
  requests_to_run <- request_grid |>
    anti_join(
      successful_requests,
      by = c("query_id", "result_page")
    )
} else {
  requests_to_run <- request_grid
}


message(
  "\nRequests already completed: ",
  nrow(request_grid) - nrow(requests_to_run),
  "\nRequests remaining: ",
  nrow(requests_to_run)
)


new_results <- list()
failure_count <- 0L
attempt_count <- 0L


if (nrow(requests_to_run) > 0) {
  for (i in seq_len(nrow(requests_to_run))) {
    current <- requests_to_run[i, ]
    attempt_count <- attempt_count + 1L
    
    message(
      "\n[", i, "/", nrow(requests_to_run), "] ",
      "Searching ", current$query_id,
      ", page ", current$result_page,
      ": ", str_trunc(current$query, 100)
    )
    
    result <- tryCatch(
      search_brave_page(
        query = current$query,
        page_number = current$result_page,
        query_metadata = current,
        api_key = brave_api_key,
        config = config
      ),
      error = function(e) e
    )
    
    attempted_at <- format(
      Sys.time(),
      tz = "UTC",
      usetz = TRUE
    )
    
    if (inherits(result, "error")) {
      failure_count <- failure_count + 1L
      
      log_row <- tibble(
        query_id = current$query_id,
        result_page = as.integer(current$result_page),
        status = "error",
        rows_returned = 0L,
        message = conditionMessage(result),
        attempted_at_utc = attempted_at
      )
      
      message("Request failed: ", conditionMessage(result))
    } else {
      log_row <- tibble(
        query_id = current$query_id,
        result_page = as.integer(current$result_page),
        status = "success",
        rows_returned = nrow(result),
        message = if_else(
          nrow(result) == 0,
          "No results returned",
          ""
        ),
        attempted_at_utc = attempted_at
      )
      
      if (nrow(result) > 0) {
        new_results[[length(new_results) + 1L]] <- result
        
        existing_raw_results <- bind_rows(
          existing_raw_results,
          result
        )
        
        write_csv(
          existing_raw_results,
          raw_results_file,
          na = ""
        )
      }
    }
    
    request_log <- bind_rows(
      request_log,
      log_row
    )
    
    write_csv(
      request_log,
      request_log_file,
      na = ""
    )
    
    current_failure_proportion <- failure_count / attempt_count
    
    if (
      attempt_count >= 5 &&
      current_failure_proportion >
      config$maximum_failure_proportion
    ) {
      stop(
        paste0(
          "Execution stopped because ",
          round(100 * current_failure_proportion, 1),
          "% of attempted requests failed. ",
          "Inspect brave_request_log.csv before resuming."
        ),
        call. = FALSE
      )
    }
  }
}


all_results <- existing_raw_results |>
  distinct(
    query_id,
    result_page,
    rank,
    url,
    .keep_all = TRUE
  )


if (nrow(all_results) == 0) {
  stop(
    "No Brave search results were collected.",
    call. = FALSE
  )
}


# ==============================================================================
# 8. URL CLEANING AND RESULT VALIDATION
# ==============================================================================

normalized_results <- all_results |>
  mutate(
    title = str_squish(coalesce(title, "")),
    description = str_squish(coalesce(description, "")),
    url = str_squish(coalesce(url, "")),
    normalized_url = normalize_url(
      url,
      config$tracking_parameters
    ),
    domain = extract_domain(normalized_url),
    official_domain = is_official_domain(domain),
    result_record_id = digest::digest(
      paste(
        query_id,
        result_page,
        rank,
        url,
        sep = "||"
      ),
      algo = "sha256",
      serialize = FALSE
    )
  ) |>
  filter(
    nzchar(url),
    !is.na(normalized_url),
    nzchar(normalized_url),
    str_detect(normalized_url, regex("^https?://"))
  )


write_csv(
  normalized_results,
  file.path(
    config$output_dir,
    "brave_results_normalized_long.csv"
  ),
  na = ""
)


# ==============================================================================
# 9. METADATA-SCREENING PATTERNS
# ==============================================================================

cocaine_pattern <- regex(
  paste(
    c(
      "\\bcocaine\\b",
      "\\bcocaïne\\b",
      "\\bcocaína\\b",
      "\\bcocaina\\b",
      "\\bkokain\\b",
      "\\bkokaina\\b",
      "\\bcocaină\\b",
      "\\bкокаин\\b"
    ),
    collapse = "|"
  ),
  ignore_case = TRUE
)


movement_pattern <- regex(
  paste(
    c(
      "traffick",
      "smuggl",
      "transport",
      "shipment",
      "shipped",
      "consignment",
      "distribution",
      "distribut",
      "delivered",
      "delivery",
      "moved",
      "movement",
      "route",
      "inland",
      "import",
      "export",
      "transit",
      "courier",
      "lorry",
      "truck",
      "haulage",
      "container",
      "warehouse",
      "storage",
      "depot",
      "vervoer",
      "vervoerd",
      "transportée",
      "transportada",
      "transportado",
      "transportiert",
      "trasportata",
      "dystrybucj",
      "transportowana",
      "transportată",
      "transporterades",
      "contrebande",
      "contrabando"
    ),
    collapse = "|"
  ),
  ignore_case = TRUE
)


enforcement_pattern <- regex(
  paste(
    c(
      "police",
      "customs",
      "seiz",
      "arrest",
      "detained",
      "court",
      "trial",
      "prosecut",
      "investigation",
      "investigat",
      "authorities",
      "law enforcement",
      "raid",
      "convicted",
      "sentenced",
      "operation",
      "inbeslag",
      "politie",
      "douane",
      "saisie",
      "douane",
      "enquête",
      "incaut",
      "policía",
      "detenido",
      "apreensão",
      "polícia",
      "beschlagnahmt",
      "Polizei",
      "festgenommen",
      "sequestro",
      "polizia",
      "indagine",
      "przejęcie",
      "policja",
      "zatrzymany",
      "captură",
      "poliția",
      "beslag",
      "polis"
    ),
    collapse = "|"
  ),
  ignore_case = TRUE
)


network_pattern <- regex(
  paste(
    c(
      "criminal network",
      "drug network",
      "trafficking network",
      "distribution network",
      "organised crime",
      "organized crime",
      "crime group",
      "criminal group",
      "gang",
      "cartel",
      "EncroChat",
      "Sky ECC",
      "réseau",
      "red de distribución",
      "rede de distribuição",
      "Verteilernetz",
      "rete di distribuzione",
      "sieć dystrybucji",
      "rețea de distribuție"
    ),
    collapse = "|"
  ),
  ignore_case = TRUE
)


travel_pattern <- regex(
  paste(
    c(
      "travel blog",
      "travel guide",
      "things to do",
      "places to visit",
      "holiday guide",
      "vacation guide",
      "tourist attractions",
      "best hotels",
      "best hostels",
      "where to stay",
      "trip itinerary",
      "travel itinerary",
      "city break",
      "backpacking guide",
      "restaurant guide",
      "nightlife guide",
      "destination guide",
      "booking\\.com",
      "tripadvisor"
    ),
    collapse = "|"
  ),
  ignore_case = TRUE
)


academic_pattern <- regex(
  paste(
    c(
      "journal article",
      "research paper",
      "working paper",
      "thesis",
      "dissertation",
      "abstract",
      "methodology",
      "doi\\.org",
      "university",
      "researchgate",
      "academia\\.edu"
    ),
    collapse = "|"
  ),
  ignore_case = TRUE
)


generic_drug_pattern <- regex(
  paste(
    c(
      "drug use",
      "substance use",
      "addiction treatment",
      "rehabilitation",
      "health effects",
      "nightlife drugs",
      "party drugs",
      "possession law",
      "legal status"
    ),
    collapse = "|"
  ),
  ignore_case = TRUE
)


# ==============================================================================
# 10. SCREEN RESULTS AT THE QUERY-MATCH LEVEL
# ==============================================================================

screened_long_results <- normalized_results |>
  mutate(
    metadata_text = str_squish(
      paste(title, description)
    ),
    
    mentions_cocaine = str_detect(
      metadata_text,
      cocaine_pattern
    ),
    
    mentions_movement = str_detect(
      metadata_text,
      movement_pattern
    ),
    
    mentions_enforcement = str_detect(
      metadata_text,
      enforcement_pattern
    ),
    
    mentions_network = str_detect(
      metadata_text,
      network_pattern
    ),
    
    has_travel_signals = str_detect(
      metadata_text,
      travel_pattern
    ),
    
    has_academic_signals = str_detect(
      metadata_text,
      academic_pattern
    ),
    
    has_generic_drug_signals = str_detect(
      metadata_text,
      generic_drug_pattern
    ),
    
    # Scoring is for workload prioritization only.
    metadata_priority_score =
      3L * as.integer(mentions_cocaine) +
      2L * as.integer(mentions_movement) +
      2L * as.integer(mentions_enforcement) +
      1L * as.integer(mentions_network) +
      2L * as.integer(official_domain) -
      3L * as.integer(
        has_travel_signals & !mentions_enforcement
      ) -
      1L * as.integer(
        has_generic_drug_signals &
          !mentions_movement &
          !mentions_enforcement
      ),
    
    # Broad screen:
    # Preserve potentially relevant results even when the snippet is incomplete.
    broad_metadata_eligible =
      (
        mentions_cocaine &
          (
            mentions_movement |
              mentions_enforcement |
              mentions_network
          )
      ) |
      (
        official_domain &
          (
            mentions_cocaine |
              mentions_movement |
              mentions_enforcement
          )
      ),
    
    # Strict screen:
    # Intended for priority review, not as the sole source of documents.
    strict_metadata_eligible =
      mentions_cocaine &
      (
        mentions_movement |
          mentions_network
      ) &
      (
        mentions_enforcement |
          official_domain
      ) &
      !(
        has_travel_signals &
          !mentions_enforcement &
          !official_domain
      ) &
      metadata_priority_score >= config$strict_score_threshold,
    
    metadata_screening_reason = case_when(
      strict_metadata_eligible ~
        "Passed strict metadata screen",
      
      broad_metadata_eligible &
        has_travel_signals &
        !mentions_enforcement ~
        "Broad pass; travel signal requires full-text verification",
      
      broad_metadata_eligible &
        !mentions_enforcement ~
        "Broad pass; no enforcement term in metadata",
      
      broad_metadata_eligible &
        !mentions_movement ~
        "Broad pass; no movement term in metadata",
      
      broad_metadata_eligible ~
        "Passed broad metadata screen",
      
      !mentions_cocaine &
        !official_domain ~
        "No cocaine term in metadata",
      
      mentions_cocaine &
        !mentions_movement &
        !mentions_enforcement &
        !mentions_network ~
        "Cocaine mentioned without trafficking evidence in metadata",
      
      has_travel_signals &
        !mentions_enforcement ~
        "Travel signal without enforcement evidence",
      
      TRUE ~
        "Insufficient metadata evidence"
    )
  )


write_csv(
  screened_long_results,
  file.path(
    config$output_dir,
    "brave_results_screened_long.csv"
  ),
  na = ""
)


# ==============================================================================
# 11. DEDUPLICATE WHILE PRESERVING PROVENANCE
# ==============================================================================

deduplicated_results <- screened_long_results |>
  arrange(
    normalized_url,
    desc(strict_metadata_eligible),
    desc(broad_metadata_eligible),
    desc(metadata_priority_score),
    rank
  ) |>
  group_by(normalized_url) |>
  summarise(
    title = first(title[nzchar(title)], default = ""),
    url = first(url[nzchar(url)], default = ""),
    description = first(
      description[nzchar(description)],
      default = ""
    ),
    domain = first(domain),
    official_domain = any(official_domain, na.rm = TRUE),
    
    best_rank = safe_min_integer(rank),
    query_match_count = n_distinct(query_id),
    
    matched_query_ids = collapse_unique(query_id),
    matched_themes = collapse_unique(theme),
    matched_queries = collapse_unique(matched_query),
    matched_languages = collapse_unique(language),
    matched_region_ids = collapse_unique(region_id),
    
    result_pages = collapse_unique(result_page),
    first_retrieved_at_utc = min(
      retrieved_at_utc,
      na.rm = TRUE
    ),
    
    mentions_cocaine = any(
      mentions_cocaine,
      na.rm = TRUE
    ),
    
    mentions_movement = any(
      mentions_movement,
      na.rm = TRUE
    ),
    
    mentions_enforcement = any(
      mentions_enforcement,
      na.rm = TRUE
    ),
    
    mentions_network = any(
      mentions_network,
      na.rm = TRUE
    ),
    
    has_travel_signals = any(
      has_travel_signals,
      na.rm = TRUE
    ),
    
    has_academic_signals = any(
      has_academic_signals,
      na.rm = TRUE
    ),
    
    has_generic_drug_signals = any(
      has_generic_drug_signals,
      na.rm = TRUE
    ),
    
    metadata_priority_score = safe_max_numeric(
      metadata_priority_score
    ),
    
    broad_metadata_eligible = any(
      broad_metadata_eligible,
      na.rm = TRUE
    ),
    
    strict_metadata_eligible = any(
      strict_metadata_eligible,
      na.rm = TRUE
    ),
    
    metadata_screening_reason = collapse_unique(
      metadata_screening_reason
    ),
    
    .groups = "drop"
  ) |>
  mutate(
    source_id = vapply(
      normalized_url,
      function(x) {
        digest(
          x,
          algo = "sha256",
          serialize = FALSE
        )
      },
      character(1)
    )
  ) |>
  arrange(
    desc(strict_metadata_eligible),
    desc(broad_metadata_eligible),
    desc(metadata_priority_score),
    best_rank
  )


# ==============================================================================
# 12. PRODUCE AUDIT AND DOWNSTREAM FILES
# ==============================================================================

all_deduplicated_file <- file.path(
  config$output_dir,
  "brave_results_all_deduplicated.csv"
)

broad_file <- file.path(
  config$output_dir,
  "brave_results_broad_screen.csv"
)

strict_file <- file.path(
  config$output_dir,
  "brave_results_strict_screen.csv"
)

rejected_file <- file.path(
  config$output_dir,
  "brave_results_rejected.csv"
)

downstream_file <- file.path(
  config$output_dir,
  "brave_results_deduplicated.csv"
)


write_csv(
  deduplicated_results,
  all_deduplicated_file,
  na = ""
)


broad_results <- deduplicated_results |>
  filter(broad_metadata_eligible)

write_csv(
  broad_results,
  broad_file,
  na = ""
)


strict_results <- deduplicated_results |>
  filter(strict_metadata_eligible)

write_csv(
  strict_results,
  strict_file,
  na = ""
)


rejected_results <- deduplicated_results |>
  filter(!broad_metadata_eligible)

write_csv(
  rejected_results,
  rejected_file,
  na = ""
)


# The downstream file retains the existing filename expected by the Ollama
# pipeline.

if (config$use_broad_output_for_downstream) {
  downstream_results <- broad_results
} else {
  downstream_results <- strict_results
}

write_csv(
  downstream_results,
  downstream_file,
  na = ""
)


# ==============================================================================
# 13. QUALITY-CONTROL SAMPLE
# ==============================================================================

set.seed(20261208)

quality_control_sample <- bind_rows(
  strict_results |>
    mutate(screen_group = "strict_pass") |>
    slice_sample(n = min(20L, n())),
  
  broad_results |>
    filter(!strict_metadata_eligible) |>
    mutate(screen_group = "broad_only") |>
    slice_sample(n = min(20L, n())),
  
  rejected_results |>
    mutate(screen_group = "rejected") |>
    slice_sample(n = min(20L, n()))
) |>
  distinct(normalized_url, .keep_all = TRUE) |>
  mutate(
    manual_relevance = "",
    manual_city_eligibility = "",
    manual_travel_page = "",
    reviewer_notes = ""
  )


write_csv(
  quality_control_sample,
  file.path(
    config$output_dir,
    "metadata_screen_quality_control_sample.csv"
  ),
  na = ""
)


# ==============================================================================
# 14. DOMAIN AND QUERY DIAGNOSTICS
# ==============================================================================

domain_diagnostics <- deduplicated_results |>
  group_by(domain) |>
  summarise(
    unique_urls = n(),
    broad_passes = sum(
      broad_metadata_eligible,
      na.rm = TRUE
    ),
    strict_passes = sum(
      strict_metadata_eligible,
      na.rm = TRUE
    ),
    travel_signal_urls = sum(
      has_travel_signals,
      na.rm = TRUE
    ),
    average_priority_score = mean(
      metadata_priority_score,
      na.rm = TRUE
    ),
    official_domain = any(
      official_domain,
      na.rm = TRUE
    ),
    .groups = "drop"
  ) |>
  arrange(
    desc(unique_urls),
    desc(strict_passes)
  )


write_csv(
  domain_diagnostics,
  file.path(
    config$output_dir,
    "domain_diagnostics.csv"
  ),
  na = ""
)


query_diagnostics <- screened_long_results |>
  group_by(
    query_id,
    theme,
    language,
    region_id,
    matched_query
  ) |>
  summarise(
    result_rows = n(),
    unique_urls = n_distinct(normalized_url),
    broad_pass_rows = sum(
      broad_metadata_eligible,
      na.rm = TRUE
    ),
    strict_pass_rows = sum(
      strict_metadata_eligible,
      na.rm = TRUE
    ),
    travel_signal_rows = sum(
      has_travel_signals,
      na.rm = TRUE
    ),
    official_domain_rows = sum(
      official_domain,
      na.rm = TRUE
    ),
    broad_pass_rate = mean(
      broad_metadata_eligible,
      na.rm = TRUE
    ),
    strict_pass_rate = mean(
      strict_metadata_eligible,
      na.rm = TRUE
    ),
    travel_signal_rate = mean(
      has_travel_signals,
      na.rm = TRUE
    ),
    .groups = "drop"
  ) |>
  arrange(
    desc(strict_pass_rate),
    desc(broad_pass_rate),
    desc(unique_urls)
  )


write_csv(
  query_diagnostics,
  file.path(
    config$output_dir,
    "query_diagnostics.csv"
  ),
  na = ""
)


# Queries with high travel contamination or no useful results.

query_review_flags <- query_diagnostics |>
  mutate(
    review_flag = case_when(
      unique_urls == 0 ~
        "No results",
      
      strict_pass_rows == 0 &
        broad_pass_rows == 0 ~
        "No metadata-eligible results",
      
      travel_signal_rate >= 0.40 ~
        "High travel contamination",
      
      strict_pass_rate <= 0.05 &
        unique_urls >= 10 ~
        "Low strict-pass rate",
      
      TRUE ~
        "No immediate issue"
    )
  ) |>
  filter(review_flag != "No immediate issue")


write_csv(
  query_review_flags,
  file.path(
    config$output_dir,
    "query_review_flags.csv"
  ),
  na = ""
)


# ==============================================================================
# 15. RUN SUMMARY
# ==============================================================================

summary_table <- tibble(
  metric = c(
    "Queries selected",
    "Requested pages",
    "Successful requests",
    "Failed requests",
    "Raw query-result rows",
    "Valid normalized rows",
    "Unique normalized URLs",
    "Broad metadata passes",
    "Strict metadata passes",
    "Rejected by broad metadata screen",
    "Downstream output rows",
    "URLs with travel signals",
    "Official-domain URLs"
  ),
  
  value = c(
    nrow(queries_to_run),
    nrow(request_grid),
    sum(request_log$status == "success"),
    sum(request_log$status == "error"),
    nrow(all_results),
    nrow(normalized_results),
    nrow(deduplicated_results),
    nrow(broad_results),
    nrow(strict_results),
    nrow(rejected_results),
    nrow(downstream_results),
    sum(
      deduplicated_results$has_travel_signals,
      na.rm = TRUE
    ),
    sum(
      deduplicated_results$official_domain,
      na.rm = TRUE
    )
  )
)


write_csv(
  summary_table,
  file.path(
    config$output_dir,
    "collection_summary.csv"
  ),
  na = ""
)


message("\n============================================================")
message("BRAVE SEARCH COLLECTION COMPLETE")
message("============================================================")
message("Output directory: ", normalizePath(config$output_dir))
message("")
message("Primary downstream file:")
message("  ", downstream_file)
message("")
message("Unique URLs: ", nrow(deduplicated_results))
message("Broad metadata passes: ", nrow(broad_results))
message("Strict metadata passes: ", nrow(strict_results))
message("Rejected records retained: ", nrow(rejected_results))
message("")
message("Review these diagnostic files before the full Ollama run:")
message("  metadata_screen_quality_control_sample.csv")
message("  query_diagnostics.csv")
message("  query_review_flags.csv")
message("  domain_diagnostics.csv")
message("============================================================")
