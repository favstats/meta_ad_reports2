options(timeout = 600)

# Ensure gh::gh() picks up an auth token regardless of which env var the runner
# populates. Without this we fall back to unauthenticated requests and trip the
# 60 req/hr IP-based GitHub API rate limit partway through the 204-country
# release pre-flight (see issue: rate-limit at country ~61).
gh_token_value <- Sys.getenv("GH_PAT", unset =
  Sys.getenv("GITHUB_PAT", unset =
    Sys.getenv("GH_TOKEN", unset =
      Sys.getenv("GITHUB_TOKEN", unset = ""))))
if (nzchar(gh_token_value)) {
  Sys.setenv(
    GITHUB_PAT = gh_token_value,
    GITHUB_TOKEN = gh_token_value,
    GH_TOKEN = gh_token_value
  )
} else {
  warning("No GitHub token found in env (GH_PAT/GITHUB_PAT/GH_TOKEN/GITHUB_TOKEN); release API calls will be unauthenticated and rate-limited.")
}

pacman::p_load(
  dplyr,
  fs,
  glue,
  httr,
  janitor,
  jsonlite,
  lubridate,
  piggyback,
  purrr,
  readr,
  stringr,
  tibble,
  tidyr,
  vroom
)

source("utils.R")

parse_env_list <- function(name, default) {
  value <- Sys.getenv(name, unset = default)
  value %>%
    str_split("[,\\s]+") %>%
    unlist() %>%
    str_trim() %>%
    discard(~ .x == "")
}

env_or_default <- function(name, default) {
  value <- Sys.getenv(name, unset = "")
  if (nzchar(value)) value else default
}

EU_TTPA_COUNTRIES <- c(
  "AT", "BE", "BG", "CY", "CZ", "DE", "DK", "EE", "ES", "FI", "FR", "GR",
  "HR", "HU", "IE", "IT", "LT", "LU", "LV", "MT", "NL", "PL", "PT", "RO",
  "SE", "SI", "SK", "YT", "AX", "BL", "GF", "GP", "MF", "MQ", "RE"
)

PRIORITY_COUNTRIES <- c(
  "US", "GB", "CA", "AU", "BR", "MX", "IN", "CH", "NO", "JP", "KR", "TW",
  "NZ", "IL", "ZA", "AR", "CO", "CL", "UA", "RS", "SG", "TR"
)

default_countries <- function() {
  codes <- readRDS("cntry_list.rds") %>%
    pull(iso2) %>%
    str_to_upper() %>%
    unique()
  include_eu <- tolower(Sys.getenv("INCLUDE_EU_COUNTRIES", "false")) %in% c("1", "true", "yes")
  if (!include_eu) {
    codes <- setdiff(codes, EU_TTPA_COUNTRIES)
  }
  codes
}

requested_countries <- Sys.getenv("REPORT_COUNTRIES", unset = "")
countries <- if (!nzchar(requested_countries) || str_to_upper(requested_countries) %in% c("ALL", "WORLD")) {
  default_countries()
} else {
  parse_env_list("REPORT_COUNTRIES", requested_countries) %>% str_to_upper()
}

time_presets <- parse_env_list("REPORT_TIME_PRESETS", "last_7_days")
start_date <- ymd(env_or_default("REPORT_START_DATE", as.character(today() - days(14))))
end_date <- ymd(env_or_default("REPORT_END_DATE", as.character(today() - days(2))))
max_jobs_env <- Sys.getenv("REPORT_MAX_DOWNLOADS", unset = Sys.getenv("REPORT_MAX_DATES", unset = ""))
max_jobs <- suppressWarnings(as.integer(max_jobs_env))
report_repo <- Sys.getenv("REPORT_REPO", unset = "favstats/meta_ad_reports2")

if (!nzchar(max_jobs_env)) {
  max_jobs <- 800L
}

if (is.na(start_date) || is.na(end_date)) {
  stop("REPORT_START_DATE and REPORT_END_DATE must be parseable YYYY-MM-DD dates.")
}

base_request_file <- Sys.getenv("REPORT_GRAPHQL_BODY", unset = "f74570bcb55e676a1b7b72626d0049f8.txt")
if (!file.exists(base_request_file)) {
  stop("Missing base GraphQL request body: ", base_request_file)
}

base_body <- read_file(base_request_file)
base_query <- httr::parse_url(paste0("https://www.facebook.com/?", base_body))$query
base_query$variables <- NULL

dates <- seq.Date(start_date, end_date, by = "day")
years_needed <- sort(unique(lubridate::year(dates)))

shard_tags <- tidyr::expand_grid(country = countries, time_preset = time_presets, yr = years_needed) %>%
  transmute(tag = paste0(country, "-", time_preset, "-", yr)) %>%
  pull(tag)

shard_repos <- ensure_and_get_releases(report_repo, shard_tags, create_missing = TRUE)

if (min(dates) <= as.Date("2026-11-30")) {
  legacy_tags <- tidyr::expand_grid(country = countries, time_preset = time_presets) %>%
    transmute(tag = paste0(country, "-", time_preset)) %>%
    pull(tag)
  legacy_repos <- ensure_and_get_releases(report_repo, legacy_tags, create_missing = FALSE)
  all_repos <- bind_rows(shard_repos, legacy_repos)
} else {
  all_repos <- shard_repos
}

latest_dir <- tempfile("meta-report-latest-")
dir_create(latest_dir)
on.exit(unlink(latest_dir, recursive = TRUE, force = TRUE), add = TRUE)

existing_assets <- if (nrow(all_repos) == 0) {
  tibble(base_tag = character(), report_date = as.Date(character()), asset_count = integer())
} else {
  all_repos %>%
    filter(!is.na(file_name), file_name != "", file_name != "latest.rds") %>%
    mutate(
      base_tag = str_remove(tag, "-\\d{4}$"),
      report_date = ymd(str_extract(file_name, "\\d{4}-\\d{2}-\\d{2}")),
      ext = str_extract(file_name, "[^.]+$")
    ) %>%
    filter(!is.na(report_date), ext %in% c("rds", "zip")) %>%
    distinct(base_tag, report_date, ext) %>%
    count(base_tag, report_date, name = "asset_count")
}

fetch_report_download_uri <- function(country, report_date, time_preset) {
  body <- base_query
  body$variables <- toJSON(
    list(country = country, reportDS = as.character(report_date), timePreset = time_preset),
    auto_unbox = TRUE
  )
  
  response <- RETRY(
    "POST",
    "https://www.facebook.com/api/graphql/",
    body = body,
    encode = "form",
    user_agent("Mozilla/5.0"),
    times = 4,
    pause_base = 2
  )
  
  if (http_error(response)) {
    warning("GraphQL request failed for ", country, " ", report_date, " ", time_preset)
    return(NA_character_)
  }
  
  parsed <- fromJSON(content(response, as = "text", encoding = "UTF-8"), simplifyVector = FALSE)
  uri <- parsed$data$ad_library_report$download_uri
  if (is.null(uri) || !nzchar(uri)) {
    return(NA_character_)
  }
  
  uri
}

process_report <- function(country, report_date, time_preset) {
  base_tag <- paste0(country, "-", time_preset)
  shard_tag <- paste0(base_tag, "-", lubridate::year(report_date))
  message(glue("Backfilling {shard_tag} {report_date}"))
  
  download_uri <- fetch_report_download_uri(country, report_date, time_preset)
  if (is.na(download_uri)) {
    message(glue("No download URI for {shard_tag} {report_date}"))
    return(invisible(FALSE))
  }
  
  work_dir <- tempfile("meta-report-")
  dir_create(work_dir)
  on.exit(unlink(work_dir, recursive = TRUE, force = TRUE), add = TRUE)
  
  zip_file <- path(work_dir, paste0(report_date, ".zip"))
  rds_file <- path(work_dir, paste0(report_date, ".rds"))
  
  download.file(download_uri, zip_file, mode = "wb", quiet = TRUE)
  
  extract_dir <- path(work_dir, "extracted")
  dir_create(extract_dir)
  unzip(zip_file, exdir = extract_dir)
  
  extracted_path <- dir(extract_dir, full.names = TRUE, recursive = FALSE) %>%
    keep(~ str_detect(.x, "advert")) %>%
    keep(~ str_detect(.x, country) && str_detect(.x, time_preset))
  
  if (length(extracted_path) == 0) {
    warning("No extracted advertiser file for ", shard_tag, " ", report_date)
    return(invisible(FALSE))
  }
  
  report_data <- vroom(extracted_path[1], show_col_types = FALSE) %>%
    clean_names() %>%
    mutate(date = str_extract(path_file(extracted_path[1]), "\\d{4}-\\d{2}-\\d{2}")) %>%
    mutate(across(everything(), as.character)) %>%
    mutate(path = extracted_path[1], tf = time_preset, cntry = country)
  
  if ("name_disclaimer_amount" %in% names(report_data)) {
    report_data <- report_data %>%
      filter(is.na(name_disclaimer_amount)) %>%
      remove_empty()
  }
  
  if (nrow(report_data) == 0) {
    warning("No rows in extracted report for ", shard_tag, " ", report_date)
    return(invisible(FALSE))
  }
  
  write_rds(report_data, rds_file, compress = "xz")
  
  pb_upload_file_fr(rds_file, repo = report_repo, tag = shard_tag, releases = shard_repos)
  pb_upload_file_fr(zip_file, repo = report_repo, tag = shard_tag, releases = shard_repos)

  latest_tag_dir <- path(latest_dir, shard_tag)
  dir_create(latest_tag_dir)
  file.copy(rds_file, path(latest_tag_dir, "latest.rds"), overwrite = TRUE)
  
  invisible(TRUE)
}

jobs <- tidyr::expand_grid(country = countries, time_preset = time_presets, report_date = dates) %>%
  mutate(
    base_tag = paste0(country, "-", time_preset),
    priority_rank = match(country, PRIORITY_COUNTRIES, nomatch = 999L)
  ) %>%
  left_join(existing_assets, by = c("base_tag", "report_date")) %>%
  filter(is.na(asset_count) | asset_count < 2) %>%
  arrange(time_preset, priority_rank, country, report_date) %>%
  select(country, time_preset, report_date)

if (is.finite(max_jobs)) {
  jobs <- slice_head(jobs, n = max_jobs)
}

message(glue("Queued {nrow(jobs)} missing report downloads across {length(shard_tags)} shard releases."))

if (nrow(jobs) == 0) {
  quit(save = "no", status = 0)
}

guard_rate_limit <- function(min_remaining = 600L) {
  rl <- tryCatch(gh::gh("GET /rate_limit", .token = gh_token_value), error = function(e) NULL)
  if (is.null(rl) || is.null(rl$resources$core)) {
    return(TRUE)
  }
  core <- rl$resources$core
  rem <- as.integer(core$remaining)
  if (is.na(rem) || rem >= min_remaining) {
    return(TRUE)
  }
  wait_sec <- max(5L, as.integer(ceiling(as.numeric(core$reset) - as.numeric(Sys.time()))) + 5L)
  if (wait_sec <= 600L) {
    message(sprintf("GitHub API remaining=%d (<%d); sleeping %ds for reset...", rem, min_remaining, wait_sec))
    Sys.sleep(wait_sec)
    return(TRUE)
  }
  message(sprintf("Pausing batch cleanly to preserve GH_PAT headroom (%d remaining, resets in %ds).", rem, wait_sec))
  FALSE
}

upload_failures <- character()
rate_exhausted <- FALSE

for (i in seq_len(nrow(jobs))) {
  if (i == 1L || (i - 1L) %% 75L == 0L) {
    if (!guard_rate_limit(600L)) {
      break
    }
  }

  job <- jobs[i, , drop = FALSE]
  message(glue("[{i}/{nrow(jobs)}]"))
  tryCatch(
    process_report(job$country, job$report_date, job$time_preset),
    error = function(e) {
      msg_txt <- conditionMessage(e)
      if (grepl("^RATE_LIMIT_EXHAUSTED:", msg_txt)) {
        message(msg_txt, " — stopping batch cleanly.")
        rate_exhausted <<- TRUE
      } else {
        msg <- glue("{job$country}-{job$time_preset} {job$report_date}: {msg_txt}")
        warning("Report processing/upload failed: ", msg)
        upload_failures <<- c(upload_failures, as.character(msg))
      }
    }
  )
  if (rate_exhausted) {
    break
  }
  Sys.sleep(runif(1, 0.2, 1.0))
}

dir(latest_dir, full.names = TRUE, recursive = FALSE) %>%
  walk(~ {
    latest_file <- path(.x, "latest.rds")
    if (!file_exists(latest_file)) {
      return(invisible(NULL))
    }
    
    tag <- path_file(.x)
    message(glue("Uploading {tag} latest.rds"))
    tryCatch(
      pb_upload_file_fr("latest.rds", repo = report_repo, tag = tag, releases = shard_repos, dir = .x),
      error = function(e) {
        msg <- glue("{tag} latest.rds: {conditionMessage(e)}")
        warning("latest.rds upload failed: ", msg)
        upload_failures <<- c(upload_failures, as.character(msg))
      }
    )
  })

if (length(upload_failures) > 0) {
  stop(
    sprintf(
      "%d report upload(s) failed; first 5:\n- %s",
      length(upload_failures),
      paste(head(upload_failures, 5), collapse = "\n- ")
    ),
    call. = FALSE
  )
}
