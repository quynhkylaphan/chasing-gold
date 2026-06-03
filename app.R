# =============================================================================
# NCAA DIVISION I OUTDOOR TRACK & FIELD — CHASING GOLD
# Fully merged version
# =============================================================================

# -----------------------------
# 1. PACKAGE SETUP
# -----------------------------
required_packages <- c(
  "shiny", "bslib", "DT", "plotly", "ggplot2", "dplyr", "tidyr", "purrr",
  "stringr", "lubridate", "scales", "readr", "httr2", "rvest", "xml2",
  "glue", "tibble", "htmltools"
)

missing_packages <- required_packages[
  !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
]

if (length(missing_packages) > 0) {
  install.packages(missing_packages, repos = "https://cloud.r-project.org")
}

invisible(lapply(required_packages, library, character.only = TRUE))

# -----------------------------
# 2. HELPERS
# -----------------------------
`%||%` <- function(x, y) {
  if (is.null(x) || length(x) == 0 || all(is.na(x))) y else x
}

safe_mean <- function(x) {
  x <- x[is.finite(x)]
  if (length(x) == 0) return(NA_real_)
  mean(x, na.rm = TRUE)
}

safe_max <- function(x) {
  x <- x[is.finite(x)]
  if (length(x) == 0) return(NA_real_)
  max(x, na.rm = TRUE)
}

safe_min <- function(x) {
  x <- x[is.finite(x)]
  if (length(x) == 0) return(NA_real_)
  min(x, na.rm = TRUE)
}

clean_school_name <- function(x) {
  x |>
    stringr::str_trim() |>
    stringr::str_replace("\\s*\\([A-Z]\\)$", "") |>
    stringr::str_replace("\\s*\\([A-Z0-9]+\\)$", "") |>
    stringr::str_squish()
}

safe_read_html <- function(url, timeout_sec = 45) {
  out <- tryCatch({
    req <- httr2::request(url) |>
      httr2::req_user_agent("ShinyDashboard/1.0") |>
      httr2::req_timeout(timeout_sec)
    resp <- httr2::req_perform(req)
    httr2::resp_body_html(resp)
  }, error = function(e) NULL)
  
  if (!is.null(out)) return(out)
  
  out <- tryCatch({
    xml2::read_html(url)
  }, error = function(e) NULL)
  
  if (!is.null(out)) return(out)
  
  stop(paste("Could not read URL:", url))
}

qualifying_url_candidates <- function() {
  list(
    "2026" = list(
      men = c(
        "https://www.tfrrs.org/lists/5602/2026_NCAA_Division_I_Outdoor_Qualifying_List?gender=m",
        "https://tf.tfrrs.org/lists/5602/2026_NCAA_Division_I_Outdoor_Qualifying_List?gender=m"
      ),
      women = c(
        "https://www.tfrrs.org/lists/5602/2026_NCAA_Division_I_Outdoor_Qualifying_List?gender=f",
        "https://tf.tfrrs.org/lists/5602/2026_NCAA_Division_I_Outdoor_Qualifying_List?gender=f"
      )
    ),
    "2025" = list(
      men = c(
        "https://www.tfrrs.org/lists/5018/2025_NCAA_Division_I_Outdoor_Qualifying_List?gender=m",
        "https://tf.tfrrs.org/lists/5018/2025_NCAA_Division_I_Outdoor_Qualifying_List?gender=m"
      ),
      women = c(
        "https://www.tfrrs.org/lists/5018/2025_NCAA_Division_I_Outdoor_Qualifying_List?gender=f",
        "https://tf.tfrrs.org/lists/5018/2025_NCAA_Division_I_Outdoor_Qualifying_List?gender=f"
      )
    ),
    "2024" = list(
      men = c(
        "https://www.tfrrs.org/lists/4544/2024_NCAA_Division_I_Outdoor_Qualifying?gender=m",
        "https://tf.tfrrs.org/lists/4544/2024_NCAA_Division_I_Outdoor_Qualifying?gender=m"
      ),
      women = c(
        "https://www.tfrrs.org/lists/4544/2024_NCAA_Division_I_Outdoor_Qualifying?gender=f",
        "https://tf.tfrrs.org/lists/4544/2024_NCAA_Division_I_Outdoor_Qualifying?gender=f"
      )
    ),
    "2023" = list(
      men = c(
        "https://www.tfrrs.org/lists/4058/2023_NCAA_Division_I_Outdoor_Qualifying?gender=m",
        "https://tf.tfrrs.org/lists/4058/2023_NCAA_Division_I_Outdoor_Qualifying?gender=m"
      ),
      women = c(
        "https://www.tfrrs.org/lists/4058/2023_NCAA_Division_I_Outdoor_Qualifying?gender=f",
        "https://tf.tfrrs.org/lists/4058/2023_NCAA_Division_I_Outdoor_Qualifying?gender=f"
      )
    )
  )
}

extract_lines <- function(page) {
  txt <- page |>
    rvest::html_element("body") |>
    rvest::html_text2()
  
  lines <- stringr::str_split(txt, "\\n")[[1]]
  lines <- stringr::str_squish(lines)
  lines[nzchar(lines)]
}

section_regex <- paste0(
  "^(100 Meters|200 Meters|400 Meters|800 Meters|1500 Meters|5000 Meters|10,000 Meters|",
  "100 Hurdles|110 Hurdles|400 Hurdles|3000 Steeplechase|4 x 100 Relay|4 x 400 Relay|",
  "High Jump|Pole Vault|Long Jump|Triple Jump|Shot Put|Discus|Hammer|Javelin|Heptathlon|Decathlon)",
  "( \\((Men|Women)\\))?$"
)

month_regex <- "^(Jan|Feb|Mar|Apr|May|Jun|Jul|Aug|Sep|Oct|Nov|Dec)\\s+\\d{1,2},\\s+\\d{4}$"
year_regex  <- "^(FR|SO|JR|SR)-\\d$"
rank_regex  <- "^\\d+$"

parse_time_to_seconds <- function(x) {
  x <- trimws(x)
  if (!nzchar(x) || is.na(x)) return(NA_real_)
  if (grepl(":", x, fixed = TRUE)) {
    parts <- strsplit(x, ":", fixed = TRUE)[[1]]
    mins  <- suppressWarnings(as.numeric(parts[1]))
    secs  <- suppressWarnings(as.numeric(parts[2]))
    return(mins * 60 + secs)
  }
  suppressWarnings(as.numeric(x))
}

parse_mark_to_numeric <- function(x) {
  readr::parse_number(x)
}

infer_event_group <- function(event) {
  dplyr::case_when(
    event %in% c("100 Meters", "200 Meters", "400 Meters", "100 Hurdles", "110 Hurdles", "400 Hurdles", "4 x 100 Relay", "4 x 400 Relay") ~ "Sprints/Hurdles",
    event %in% c("800 Meters", "1500 Meters", "5000 Meters", "10,000 Meters", "3000 Steeplechase") ~ "Distance",
    event %in% c("High Jump", "Pole Vault", "Long Jump", "Triple Jump") ~ "Jumps",
    TRUE ~ "Throws/Combined"
  )
}

infer_measure_type <- function(event, perf_label) {
  dplyr::case_when(
    perf_label %in% c("Time") ~ "track",
    perf_label %in% c("Mark") ~ "field",
    perf_label %in% c("Points") ~ "points",
    event %in% c("High Jump", "Pole Vault", "Long Jump", "Triple Jump", "Shot Put", "Discus", "Hammer", "Javelin") ~ "field",
    event %in% c("Heptathlon", "Decathlon") ~ "points",
    TRUE ~ "track"
  )
}

format_perf <- function(x, measure_type) {
  if (is.na(x)) return("—")
  if (measure_type == "track") {
    if (x >= 60) {
      mins <- floor(x / 60)
      secs <- x - mins * 60
      return(sprintf("%d:%05.2f", mins, secs))
    } else {
      return(sprintf("%.2f", x))
    }
  }
  if (measure_type == "points") return(format(round(x, 0), big.mark = ","))
  sprintf("%.2f", x)
}

school_abbrev <- function(x) {
  words <- unlist(strsplit(gsub("[^A-Za-z ]", "", x), "\\s+"))
  words <- words[nzchar(words)]
  if (length(words) == 0) return("SC")
  if (length(words) == 1) return(toupper(substr(words[1], 1, min(3, nchar(words[1])))))
  paste0(toupper(substr(words, 1, 1)), collapse = "")
}

parse_section <- function(sec_lines, forced_gender = NULL) {
  heading <- sec_lines[1]
  m <- stringr::str_match(heading, "^(.*?)(?: \\((Men|Women)\\))?$")
  event  <- stringr::str_squish(m[, 2])
  gender <- m[, 3] %||% forced_gender
  
  first_rank_idx <- which(stringr::str_detect(sec_lines, rank_regex))[1]
  if (is.na(first_rank_idx)) return(NULL)
  
  header_tokens <- sec_lines[2:(first_rank_idx - 1)]
  header_tokens <- header_tokens[header_tokens != "Top↑"]
  relay_section <- "Athletes" %in% header_tokens
  perf_label    <- intersect(c("Time", "Mark", "Points"), header_tokens)[1] %||% "Performance"
  has_conv      <- "Conv" %in% header_tokens
  has_wind      <- "Wind" %in% header_tokens
  
  out <- list()
  i <- first_rank_idx
  row_id <- 1
  
  while (i <= length(sec_lines)) {
    if (!stringr::str_detect(sec_lines[i], rank_regex)) {
      i <- i + 1
      next
    }
    
    rank <- suppressWarnings(as.integer(sec_lines[i]))
    i <- i + 1
    
    if (relay_section) {
      if (i + 3 > length(sec_lines)) break
      
      team <- sec_lines[i]; i <- i + 1
      perf <- sec_lines[i]; i <- i + 1
      athletes_text <- sec_lines[i]; i <- i + 1
      meet <- sec_lines[i]; i <- i + 1
      
      meet_date <- if (i <= length(sec_lines) && stringr::str_detect(sec_lines[i], month_regex)) sec_lines[i] else NA_character_
      if (!is.na(meet_date)) i <- i + 1
      
      out[[row_id]] <- tibble::tibble(
        rank = rank,
        athlete_name = athletes_text,
        class_year = NA_character_,
        school = team,
        performance = perf,
        conv = NA_character_,
        meet_name = meet,
        meet_date = meet_date,
        wind = NA_character_,
        relay_members = athletes_text,
        event = event,
        gender = gender,
        perf_label = perf_label,
        relay_flag = TRUE
      )
    } else {
      if (i + 3 > length(sec_lines)) break
      
      athlete <- sec_lines[i]; i <- i + 1
      
      class_year <- if (i <= length(sec_lines) && stringr::str_detect(sec_lines[i], year_regex)) sec_lines[i] else NA_character_
      if (!is.na(class_year)) i <- i + 1
      
      team <- if (i <= length(sec_lines)) sec_lines[i] else NA_character_
      i <- i + 1
      
      perf <- if (i <= length(sec_lines)) sec_lines[i] else NA_character_
      i <- i + 1
      
      conv <- NA_character_
      if (has_conv && i <= length(sec_lines)) {
        conv <- sec_lines[i]
        i <- i + 1
      }
      
      meet <- if (i <= length(sec_lines)) sec_lines[i] else NA_character_
      i <- i + 1
      
      meet_date <- if (i <= length(sec_lines) && stringr::str_detect(sec_lines[i], month_regex)) sec_lines[i] else NA_character_
      if (!is.na(meet_date)) i <- i + 1
      
      wind <- NA_character_
      if (has_wind &&
          i <= length(sec_lines) &&
          !stringr::str_detect(sec_lines[i], rank_regex) &&
          !stringr::str_detect(sec_lines[i], section_regex)) {
        wind <- sec_lines[i]
        i <- i + 1
      }
      
      out[[row_id]] <- tibble::tibble(
        rank = rank,
        athlete_name = athlete,
        class_year = class_year,
        school = team,
        performance = perf,
        conv = conv,
        meet_name = meet,
        meet_date = meet_date,
        wind = wind,
        relay_members = NA_character_,
        event = event,
        gender = gender,
        perf_label = perf_label,
        relay_flag = FALSE
      )
    }
    
    row_id <- row_id + 1
  }
  
  dplyr::bind_rows(out)
}

parse_qualifying_page <- function(url, forced_gender = NULL) {
  page  <- safe_read_html(url)
  lines <- extract_lines(page)
  
  start_idx <- which(stringr::str_detect(lines, section_regex))[1]
  if (is.na(start_idx)) stop(paste("Could not find event sections on page:", url))
  
  lines <- lines[start_idx:length(lines)]
  starts <- which(stringr::str_detect(lines, section_regex))
  ends   <- c(starts[-1] - 1, length(lines))
  
  purrr::map2_dfr(starts, ends, function(s, e) {
    parse_section(lines[s:e], forced_gender = forced_gender)
  })
}

try_parse_from_candidates <- function(urls, forced_gender) {
  for (u in urls) {
    message("Trying: ", u)
    out <- tryCatch(parse_qualifying_page(u, forced_gender = forced_gender), error = function(e) NULL)
    if (!is.null(out) && nrow(out) > 0) {
      message("Success: ", u)
      return(out)
    }
  }
  NULL
}

score_live_dataset <- function(df) {
  today <- Sys.Date()
  
  df |>
    dplyr::mutate(
      meet_date = suppressWarnings(lubridate::mdy(meet_date)),
      event_group = infer_event_group(event),
      measure_type = infer_measure_type(event, perf_label),
      performance_numeric = dplyr::case_when(
        measure_type == "track"  ~ vapply(performance, parse_time_to_seconds, numeric(1)),
        measure_type == "field"  ~ vapply(performance, parse_mark_to_numeric, numeric(1)),
        measure_type == "points" ~ vapply(performance, parse_mark_to_numeric, numeric(1)),
        TRUE ~ NA_real_
      ),
      class_num = dplyr::case_when(
        class_year == "FR-1" ~ 1L,
        class_year == "SO-2" ~ 2L,
        class_year == "JR-3" ~ 3L,
        class_year == "SR-4" ~ 4L,
        TRUE ~ NA_integer_
      ),
      days_since_meet = as.numeric(today - meet_date),
      school_clean = clean_school_name(school),
      school_base = stringr::str_remove(school, " \\([A-Z]\\)$")
    ) |>
    dplyr::group_by(season, gender, event) |>
    dplyr::mutate(
      event_entries = dplyr::n(),
      leader_value = dplyr::case_when(
        measure_type == "track" ~ suppressWarnings(min(performance_numeric, na.rm = TRUE)),
        TRUE ~ suppressWarnings(max(performance_numeric, na.rm = TRUE))
      ),
      leader_value = dplyr::if_else(is.infinite(leader_value), NA_real_, leader_value),
      gap_from_leader_pct = dplyr::case_when(
        is.na(leader_value) ~ NA_real_,
        measure_type == "track" ~ (performance_numeric - leader_value) / pmax(abs(leader_value), 1e-9) * 100,
        TRUE ~ (leader_value - performance_numeric) / pmax(abs(leader_value), 1e-9) * 100
      ),
      rank_score = dplyr::if_else(event_entries > 1, 100 * (1 - (rank - 1) / (event_entries - 1)), 100),
      gap_score = pmax(0, 100 - pmax(dplyr::coalesce(gap_from_leader_pct, 0), 0) * 10),
      recency_score = pmax(35, 100 - pmin(dplyr::coalesce(days_since_meet, 999), 120) * 0.65),
      class_score = dplyr::case_when(
        is.na(class_num) ~ 80,
        class_num == 1 ~ 88,
        class_num == 2 ~ 84,
        class_num == 3 ~ 80,
        class_num == 4 ~ 76,
        TRUE ~ 80
      ),
      pipeline_score = round(0.60 * rank_score + 0.25 * gap_score + 0.10 * recency_score + 0.05 * class_score, 1),
      predicted_tier = dplyr::case_when(
        pipeline_score >= 85 ~ "Tier 3 — National Podium",
        pipeline_score >= 70 ~ "Tier 2 — NCAA Finals",
        TRUE ~ "Tier 1 — Qualifier"
      ),
      tier1_prob = pmax(0.05, pmin(0.90, 1 - pipeline_score / 120)),
      tier3_prob = pmax(0.02, pmin(0.92, (pipeline_score - 55) / 45))
    ) |>
    dplyr::ungroup() |>
    dplyr::mutate(
      tier2_prob = pmax(0.03, 1 - tier1_prob - tier3_prob),
      prob_sum = tier1_prob + tier2_prob + tier3_prob,
      tier1_prob = tier1_prob / prob_sum,
      tier2_prob = tier2_prob / prob_sum,
      tier3_prob = tier3_prob / prob_sum
    ) |>
    dplyr::select(-prob_sum)
}

load_live_tfrrs_data <- function(force_refresh = FALSE, cache_hours = 12) {
  cache_dir <- "cache"
  if (!dir.exists(cache_dir)) dir.create(cache_dir, recursive = TRUE)
  cache_file <- file.path(cache_dir, "tfrrs_ncaa_d1_outdoor_4yrs.rds")
  
  if (file.exists(cache_file) && !force_refresh) {
    age_hours <- as.numeric(difftime(Sys.time(), file.info(cache_file)$mtime, units = "hours"))
    if (!is.na(age_hours) && age_hours < cache_hours) {
      message("Loading cached 4-year TFRRS data...")
      cached <- readRDS(cache_file)
      
      if (!"school_clean" %in% names(cached)) {
        cached <- cached |>
          dplyr::mutate(school_clean = clean_school_name(school))
      }
      
      if (!"school_base" %in% names(cached)) {
        cached <- cached |>
          dplyr::mutate(school_base = stringr::str_remove(school, " \\([A-Z]\\)$"))
      }
      
      return(cached)
    }
  }
  
  url_map <- qualifying_url_candidates()
  season_dfs <- list()
  
  for (yr in names(url_map)) {
    message("Pulling season: ", yr)
    
    men_df <- try_parse_from_candidates(url_map[[yr]]$men, forced_gender = "Men")
    women_df <- try_parse_from_candidates(url_map[[yr]]$women, forced_gender = "Women")
    
    year_df <- dplyr::bind_rows(men_df, women_df)
    
    if (!is.null(year_df) && nrow(year_df) > 0) {
      year_df <- year_df |>
        dplyr::mutate(season = yr)
      season_dfs[[yr]] <- year_df
    }
  }
  
  if (length(season_dfs) == 0) {
    if (file.exists(cache_file)) {
      message("Live pull failed, loading old cache instead.")
      cached <- readRDS(cache_file)
      
      if (!"school_clean" %in% names(cached)) {
        cached <- cached |>
          dplyr::mutate(school_clean = clean_school_name(school))
      }
      
      if (!"school_base" %in% names(cached)) {
        cached <- cached |>
          dplyr::mutate(school_base = stringr::str_remove(school, " \\([A-Z]\\)$"))
      }
      
      return(cached)
    }
    stop("Could not reach any of the 4 years of TFRRS qualifying data from this R session.")
  }
  
  data <- dplyr::bind_rows(season_dfs) |>
    dplyr::filter(!is.na(school), !is.na(event), !is.na(performance)) |>
    dplyr::distinct(season, gender, event, athlete_name, school, performance, meet_name, .keep_all = TRUE) |>
    score_live_dataset()
  
  if (!"school_clean" %in% names(data)) {
    data <- data |>
      dplyr::mutate(school_clean = clean_school_name(school))
  }
  
  if (!"school_base" %in% names(data)) {
    data <- data |>
      dplyr::mutate(school_base = stringr::str_remove(school, " \\([A-Z]\\)$"))
  }
  
  saveRDS(data, cache_file)
  data
}

# -----------------------------
# 3. LOAD DATA
# -----------------------------
athletes_live <- load_live_tfrrs_data(force_refresh = FALSE, cache_hours = 999999)

if (!"school_clean" %in% names(athletes_live)) {
  athletes_live <- athletes_live |>
    dplyr::mutate(school_clean = clean_school_name(school))
}

if (!"school_base" %in% names(athletes_live)) {
  athletes_live <- athletes_live |>
    dplyr::mutate(school_base = stringr::str_remove(school, " \\([A-Z]\\)$"))
}

# -----------------------------
# 3B. OLYMPIC BENCHMARKS
# -----------------------------
olympic_benchmarks <- tibble::tribble(
  ~event,                ~gender,  ~oly_standard,
  "100 Meters",          "Men",    10.00,
  "100 Meters",          "Women",  11.07,
  "200 Meters",          "Men",    20.16,
  "200 Meters",          "Women",  22.57,
  "400 Meters",          "Men",    45.00,
  "400 Meters",          "Women",  50.95,
  "800 Meters",          "Men",    104.50,
  "800 Meters",          "Women",  119.30,
  "1500 Meters",         "Men",    213.00,
  "1500 Meters",         "Women",  239.50,
  "5000 Meters",         "Men",    786.00,
  "5000 Meters",         "Women",  888.00,
  "10,000 Meters",       "Men",    1630.00,
  "10,000 Meters",       "Women",  1860.00,
  "100 Hurdles",         "Women",  12.77,
  "110 Hurdles",         "Men",    13.27,
  "400 Hurdles",         "Men",    48.70,
  "400 Hurdles",         "Women",  54.85,
  "3000 Steeplechase",   "Men",    488.00,
  "3000 Steeplechase",   "Women",  548.00,
  "High Jump",           "Men",    2.33,
  "High Jump",           "Women",  1.97,
  "Pole Vault",          "Men",    5.82,
  "Pole Vault",          "Women",  4.73,
  "Long Jump",           "Men",    8.27,
  "Long Jump",           "Women",  6.86,
  "Triple Jump",         "Men",    17.22,
  "Triple Jump",         "Women",  14.55,
  "Shot Put",            "Men",    21.50,
  "Shot Put",            "Women",  18.80,
  "Discus",              "Men",    67.20,
  "Discus",              "Women",  64.50,
  "Hammer",              "Men",    78.20,
  "Hammer",              "Women",  74.00,
  "Javelin",             "Men",    85.50,
  "Javelin",             "Women",  64.00,
  "Decathlon",           "Men",    8460,
  "Heptathlon",          "Women",  6480
)

athletes_live <- athletes_live |>
  dplyr::left_join(olympic_benchmarks, by = c("event", "gender")) |>
  dplyr::mutate(
    olympic_gap_pct = dplyr::case_when(
      is.na(oly_standard) ~ NA_real_,
      measure_type == "track"  ~ (performance_numeric - oly_standard) / pmax(abs(oly_standard), 1e-9) * 100,
      TRUE ~ (oly_standard - performance_numeric) / pmax(abs(oly_standard), 1e-9) * 100
    ),
    olympic_gap_score = dplyr::case_when(
      is.na(olympic_gap_pct) ~ 50,
      olympic_gap_pct <= 0 ~ 100,
      TRUE ~ pmax(0, 100 - olympic_gap_pct * 12)
    )
  )

career_summary <- athletes_live |>
  dplyr::group_by(athlete_name, school_clean, gender, event) |>
  dplyr::summarise(
    seasons_on_list = dplyr::n_distinct(season),
    best_pipeline_score = safe_max(pipeline_score),
    avg_pipeline_score = safe_mean(pipeline_score),
    best_perf_numeric = dplyr::case_when(
      dplyr::first(measure_type) == "track" ~ safe_min(performance_numeric),
      TRUE ~ safe_max(performance_numeric)
    ),
    latest_season = max(season, na.rm = TRUE),
    .groups = "drop"
  )

athletes_live <- athletes_live |>
  dplyr::left_join(
    career_summary,
    by = c("athlete_name", "school_clean", "gender", "event")
  ) |>
  dplyr::mutate(
    seasons_score = pmin(100, dplyr::coalesce(seasons_on_list, 1) * 30 + 10),
    olympic_readiness_score = round(
      0.45 * dplyr::coalesce(olympic_gap_score, 50) +
        0.30 * dplyr::coalesce(pipeline_score, 0) +
        0.15 * dplyr::coalesce(seasons_score, 40) +
        0.10 * pmin(100, dplyr::coalesce(avg_pipeline_score, pipeline_score, 0)),
      1
    ),
    olympic_candidate_tier = dplyr::case_when(
      olympic_readiness_score >= 85 ~ "A — Olympic Threat",
      olympic_readiness_score >= 72 ~ "B — Olympic Watchlist",
      olympic_readiness_score >= 60 ~ "C — Development Candidate",
      TRUE ~ "D — Long-Term Prospect"
    )
  )

# -----------------------------
# 4. UI HELPERS
# -----------------------------
app_theme <- bslib::bs_theme(
  version      = 5,
  bg           = "#07182b",
  fg           = "#e8edf2",
  primary      = "#27b1ff",
  secondary    = "#133965",
  success      = "#16d3a5",
  warning      = "#f0a20a",
  danger       = "#ef4444",
  info         = "#38bdf8",
  base_font    = bslib::font_google("IBM Plex Sans"),
  heading_font = bslib::font_google("Barlow Condensed", wght = c(600, 700))
)

custom_css <- "
body { background-color: #07182b !important; }
.bslib-page-navbar .navbar { background: #081728 !important; border-bottom: 1px solid #123a62; }
.bslib-page-navbar .nav-link { color: #9fb4c9 !important; font-weight: 600; letter-spacing: .02em; }
.bslib-page-navbar .nav-link.active { color: #27b1ff !important; border-bottom: 2px solid #27b1ff; }
.sidebar { background-color: #041224 !important; border-right: 1px solid #123a62; }
.card {
  background-color: #0d2343 !important;
  border: 1px solid #164a7d !important;
  border-radius: 14px !important;
  overflow: hidden;
}
.card-header {
  background-color: #163f70 !important;
  border-bottom: 1px solid #1c548e !important;
  color: #f6f8fb !important;
  font-family: 'Barlow Condensed', sans-serif;
  font-size: 1.08rem;
  font-weight: 700;
  letter-spacing: .06em;
  text-transform: uppercase;
}
.value-box-custom {
  background: #102749;
  border-radius: 14px;
  padding: 18px 22px;
  margin-bottom: 14px;
}
.vb-value {
  font-family: 'Barlow Condensed', sans-serif;
  font-size: 2.25rem;
  font-weight: 700;
  color: #27b1ff;
  line-height: 1;
}
.vb-title {
  font-size: .9rem;
  font-weight: 700;
  letter-spacing: .08em;
  text-transform: uppercase;
  color: #7f97b0;
  margin-top: 6px;
}
.vb-sub { font-size: .92rem; color: #a8bdd2; margin-top: 4px; }

.metric-mini {
  background: #0a1d36;
  border: 1px solid #1b4e84;
  border-radius: 12px;
  padding: 14px 16px;
  text-align: center;
  height: 100%;
}
.metric-mini-label {
  color: #9db2c7;
  font-size: .84rem;
  text-transform: uppercase;
  letter-spacing: .05em;
}
.metric-mini-value {
  color: #ffffff;
  font-size: 2rem;
  font-weight: 700;
  margin-top: 6px;
}
.metric-mini-sub {
  color: #77d26f;
  font-size: 1rem;
  margin-top: 2px;
}

.profile-wrap {
  border: 2px solid #f0a20a;
  border-radius: 16px;
  background: #001a31;
  padding: 16px;
  height: 100%;
  overflow: hidden;
}
.profile-top { display: flex; justify-content: space-between; align-items: flex-start; gap: 14px; }
.profile-rank-badge {
  width: 50px; height: 74px; background: #f0b114; color: #ffffff;
  clip-path: polygon(0 0,100% 0,100% 80%,50% 100%,0 80%);
  display: flex; align-items: center; justify-content: center;
  font-weight: 800; font-size: 2rem;
}
.profile-name {
  font-family: 'Barlow Condensed', sans-serif;
  font-size: clamp(2rem, 3vw, 3rem);
  line-height: 1;
  color: #ffffff;
  word-break: break-word;
}
.profile-school {
  color: #dbe7f4;
  font-size: clamp(1.1rem, 2vw, 1.8rem);
  letter-spacing: .04em;
  text-transform: uppercase;
  margin-top: 2px;
  word-break: break-word;
}
.school-badge {
  width: 92px; height: 92px; border-radius: 12px;
  background: #6e0624; display: flex; align-items: center; justify-content: center;
  color: white; font-size: 2rem; font-weight: 800;
}
.profile-main {
  display: grid;
  grid-template-columns: 160px 1fr;
  gap: 16px;
  align-items: start;
  margin-top: 12px;
}
.avatar-circle {
  width: 150px;
  height: 150px;
  border-radius: 999px;
  background: radial-gradient(circle at 35% 30%, #5c7390, #203d62);
  border: 4px solid #aec7df;
  display: flex; align-items: center; justify-content: center;
  color: white; font-size: 2.5rem; font-weight: 700;
  margin: 0 auto;
}
.profile-detail-grid {
  display: grid;
  grid-template-columns: 1fr 1fr;
  gap: 10px 18px;
  margin-top: 4px;
}
.detail-label { color: #c6d4e3; font-size: 1rem; }
.detail-value { color: #ffffff; font-size: 1.15rem; text-align: right; font-weight: 500; overflow-wrap: anywhere; }
.readiness-box {
  margin-top: 18px;
  background: #09192e;
  border: 1px solid #f0a20a;
  border-radius: 14px;
  padding: 16px;
}
.readiness-title {
  text-align: center;
  color: #dbe7f4;
  font-family: 'Barlow Condensed', sans-serif;
  text-transform: uppercase;
  letter-spacing: .05em;
  font-size: 1.7rem;
}
.readiness-row {
  display: grid;
  grid-template-columns: 1.2fr 0.45fr 0.9fr;
  align-items: center;
  gap: 8px;
  margin-top: 10px;
}
.readiness-main-score {
  color: #f0b114;
  font-size: 4rem;
  font-weight: 800;
  text-align: center;
  border-right: 1px solid #24527f;
}
.readiness-tier-letter {
  color: #f0b114;
  font-size: 3.5rem;
  font-weight: 800;
  text-align: center;
  border-right: 1px solid #24527f;
}
.readiness-tier-text {
  color: #ffbf2f;
  font-size: 1.3rem;
  font-weight: 700;
  line-height: 1.1;
}

.school-rank-table { width: 100%; border-collapse: collapse; }
.school-rank-table th {
  color: #d3e2f0; font-size: .88rem; text-transform: uppercase;
  letter-spacing: .04em; text-align: left; padding: 10px 8px; border-bottom: 1px solid #244f7f;
}
.school-rank-table td {
  color: #ffffff; padding: 11px 8px; border-bottom: 1px solid rgba(255,255,255,.08);
  font-size: 1rem;
}
.school-rank-table .rank-gold { color: #ffbe18; font-weight: 700; }
.school-rank-table .score-gold { color: #ffbe18; font-weight: 700; text-align: right; }

.breakdown-wrap {
  background: #071c34;
  border: 1px solid #1c4d80;
  border-radius: 14px;
  padding: 18px 18px 10px 18px;
  min-height: 210px;
}
.breakdown-grid {
  display: grid;
  grid-template-columns: 180px repeat(6, minmax(70px, 1fr));
  gap: 8px;
  align-items: stretch;
}
.donut-box {
  display: flex;
  flex-direction: column;
  align-items: center;
  justify-content: center;
  border-right: 1px solid #224d79;
  min-height: 150px;
}
.donut-circle {
  width: 132px; height: 132px; border-radius: 999px;
  display: flex; align-items: center; justify-content: center;
  background:
    conic-gradient(#6fd066 0% VARPCT, #16365a VARPCT 100%);
  border: 10px solid #0f2847;
  color: #ffffff;
  font-weight: 700;
  font-size: 2rem;
}
.donut-sub { color: #d0d9e4; font-size: 1rem; text-align: center; margin-top: 8px; }
.break-item { text-align: center; padding: 8px 6px; }
.break-icon { font-size: 2.2rem; line-height: 1; }
.break-title { color: #e4edf5; font-size: 1rem; margin-top: 6px; min-height: 48px; }
.break-score { color: #5bd05b; font-size: 2.2rem; font-weight: 800; margin-top: 4px; }
.break-grade { color: #9ad89a; font-size: 1rem; }

.about-box {
  background: #071c34;
  border: 1px solid #1c4d80;
  border-radius: 14px;
  padding: 18px;
  min-height: 210px;
}
.about-title {
  color: #f0f5f9;
  font-family: 'Barlow Condensed', sans-serif;
  text-transform: uppercase;
  letter-spacing: .05em;
  font-size: 1.75rem;
}
.about-text {
  margin-top: 10px;
  color: #c9d6e2;
  font-size: 1.12rem;
  line-height: 1.7;
}
.about-link {
  margin-top: 14px;
  color: #87b6ff;
  font-size: 1rem;
}

.control-strip {
  background: linear-gradient(90deg, #08213d, #07182b);
  border: 1px solid #174977;
  border-radius: 14px;
  padding: 12px;
  margin-bottom: 14px;
}
.control-label {
  color: #f3f6fb;
  font-family: 'Barlow Condensed', sans-serif;
  font-size: 1.25rem;
  letter-spacing: .05em;
  text-transform: uppercase;
  margin-bottom: 6px;
}

.profile-detail-grid > div {
  min-width: 0;
}

@media (max-width: 1200px) {
  .profile-main {
    grid-template-columns: 1fr;
  }

  .breakdown-grid {
    grid-template-columns: 1fr 1fr 1fr;
  }

  .donut-box {
    border-right: none;
    border-bottom: 1px solid #224d79;
    padding-bottom: 12px;
    margin-bottom: 8px;
  }
}

table.dataTable thead th {
  background-color: #163f70 !important;
  color: #d9e7f5 !important;
  font-size: .78rem;
  letter-spacing: .06em;
  text-transform: uppercase;
}
table.dataTable tbody tr { background-color: #0d2343 !important; }
table.dataTable tbody tr:hover { background-color: #15365f !important; }
table.dataTable tbody td { color: #f5f8fb !important; border-color: #1c4d80 !important; }
.dataTables_wrapper { color: #f5f8fb; }
.dataTables_filter input, .dataTables_length select, .form-control, .form-select, .selectize-input, .selectize-dropdown {
  background-color: #061426 !important;
  color: #f4f7fb !important;
  border-color: #1c4d80 !important;
}
.page-item.active .page-link { background-color: #27b1ff; border-color: #27b1ff; }
.page-link { background-color: #102749 !important; color: #dce7f2 !important; border-color: #1c4d80 !important; }
"

make_value_box <- function(title, value, subtitle = NULL, color = "#1e3a5f") {
  shiny::div(
    class = "value-box-custom",
    style = glue::glue("border-left: 5px solid {color};"),
    shiny::div(class = "vb-value", value),
    shiny::div(class = "vb-title", title),
    if (!is.null(subtitle)) shiny::div(class = "vb-sub", subtitle)
  )
}

shared_filters <- function(id_prefix) {
  shiny::tagList(
    shiny::selectInput(
      paste0(id_prefix, "_gender"), "Gender",
      choices = c("All", "Men", "Women"), selected = "All"
    ),
    shiny::selectInput(
      paste0(id_prefix, "_season"), "Season",
      choices = c("All", sort(unique(athletes_live$season), decreasing = TRUE)),
      selected = "All"
    ),
    shiny::selectInput(
      paste0(id_prefix, "_group"), "Event Group",
      choices = c("All", sort(unique(athletes_live$event_group))), selected = "All"
    ),
    shiny::selectInput(
      paste0(id_prefix, "_event"), "Event",
      choices = c("All", sort(unique(athletes_live$event))), selected = "All"
    ),
    shiny::selectInput(
      paste0(id_prefix, "_school"), "School",
      choices = c("All", sort(unique(athletes_live$school_clean))), selected = "All"
    ),
    shiny::selectInput(
      paste0(id_prefix, "_class"), "Class Year",
      choices = c("All", sort(unique(stats::na.omit(athletes_live$class_year)))), selected = "All"
    ),
    shiny::sliderInput(
      paste0(id_prefix, "_pipeline"), "Min Pipeline Score",
      min = 0, max = 100, value = 0, step = 1
    )
  )
}

apply_filters <- function(data, input, prefix) {
  d <- data
  
  if (!is.null(input[[paste0(prefix, "_gender")]]) && input[[paste0(prefix, "_gender")]] != "All") {
    d <- dplyr::filter(d, gender == input[[paste0(prefix, "_gender")]])
  }
  if (!is.null(input[[paste0(prefix, "_season")]]) && input[[paste0(prefix, "_season")]] != "All") {
    d <- dplyr::filter(d, season == input[[paste0(prefix, "_season")]])
  }
  if (!is.null(input[[paste0(prefix, "_group")]]) && input[[paste0(prefix, "_group")]] != "All") {
    d <- dplyr::filter(d, event_group == input[[paste0(prefix, "_group")]])
  }
  if (!is.null(input[[paste0(prefix, "_event")]]) && input[[paste0(prefix, "_event")]] != "All") {
    d <- dplyr::filter(d, event == input[[paste0(prefix, "_event")]])
  }
  if (!is.null(input[[paste0(prefix, "_school")]]) && input[[paste0(prefix, "_school")]] != "All") {
    d <- dplyr::filter(d, school_clean == input[[paste0(prefix, "_school")]])
  }
  if (!is.null(input[[paste0(prefix, "_class")]]) && input[[paste0(prefix, "_class")]] != "All") {
    d <- dplyr::filter(d, class_year == input[[paste0(prefix, "_class")]])
  }
  if (!is.null(input[[paste0(prefix, "_pipeline")]])) {
    d <- dplyr::filter(d, pipeline_score >= input[[paste0(prefix, "_pipeline")]])
  }
  
  d
}

plotly_dark <- function(p) {
  p |>
    plotly::layout(
      paper_bgcolor = "rgba(0,0,0,0)",
      plot_bgcolor  = "rgba(0,0,0,0)",
      font          = list(color = "#dfeaf4", family = "IBM Plex Sans"),
      xaxis         = list(gridcolor = "#1e4b79", zerolinecolor = "#1e4b79"),
      yaxis         = list(gridcolor = "#1e4b79", zerolinecolor = "#1e4b79"),
      legend        = list(bgcolor = "rgba(0,0,0,0)")
    )
}

grade_word <- function(x) {
  dplyr::case_when(
    is.na(x) ~ "—",
    x >= 90 ~ "Excellent",
    x >= 80 ~ "Very Good",
    x >= 70 ~ "Good",
    x >= 60 ~ "Developing",
    TRUE ~ "Long-Term"
  )
}

profile_card_ui <- function(rec) {
  if (nrow(rec) == 0) {
    return(shiny::div(class = "profile-wrap", "No athlete found for current filters."))
  }
  
  rec <- rec[1, ]
  tier_letter <- substr(rec$olympic_candidate_tier %||% "D", 1, 1)
  school_tag <- school_abbrev(rec$school_clean %||% rec$school)
  initials <- school_abbrev(rec$athlete_name)
  meet_date_txt <- if (!is.na(rec$meet_date)) format(rec$meet_date, "%b %d, %Y") else "—"
  
  shiny::div(
    class = "profile-wrap",
    shiny::div(
      class = "profile-top",
      shiny::div(
        style = "display:flex; gap:16px; align-items:flex-start;",
        shiny::div(class = "profile-rank-badge", "1"),
        shiny::div(
          shiny::div(class = "profile-name", rec$athlete_name),
          shiny::div(class = "profile-school", rec$school_clean)
        )
      ),
      shiny::div(class = "school-badge", school_tag)
    ),
    shiny::div(
      class = "profile-main",
      shiny::div(class = "avatar-circle", initials),
      shiny::div(
        class = "profile-detail-grid",
        shiny::div(class = "detail-label", "Class"),       shiny::div(class = "detail-value", rec$class_year %||% "—"),
        shiny::div(class = "detail-label", "Event"),       shiny::div(class = "detail-value", rec$event %||% "—"),
        shiny::div(class = "detail-label", "Season"),      shiny::div(class = "detail-value", rec$season %||% "—"),
        shiny::div(class = "detail-label", "Gender"),      shiny::div(class = "detail-value", rec$gender %||% "—"),
        shiny::div(class = "detail-label", "Meet"),        shiny::div(class = "detail-value", rec$meet_name %||% "—"),
        shiny::div(class = "detail-label", "Date"),        shiny::div(class = "detail-value", meet_date_txt),
        shiny::div(class = "detail-label", "Rank"),        shiny::div(class = "detail-value", rec$rank %||% "—"),
        shiny::div(class = "detail-label", "Pipeline"),    shiny::div(class = "detail-value", round(rec$pipeline_score, 1)),
        shiny::div(class = "detail-label", "Tier 3 Prob"), shiny::div(class = "detail-value", paste0(round(100 * rec$tier3_prob, 1), "%")),
        shiny::div(class = "detail-label", "Olympic Gap"), shiny::div(class = "detail-value", paste0(round(rec$olympic_gap_pct, 1), "%"))
      )
    ),
    shiny::div(
      class = "readiness-box",
      shiny::div(class = "readiness-title", "Olympic Readiness Score"),
      shiny::div(
        class = "readiness-row",
        shiny::div(class = "readiness-main-score", round(rec$olympic_readiness_score, 1)),
        shiny::div(class = "readiness-tier-letter", tier_letter),
        shiny::div(class = "readiness-tier-text", sub("^[A-D] — ", "", rec$olympic_candidate_tier))
      )
    )
  )
}

performance_card_ui <- function(rec, hist_df, season_label = "All Seasons") {
  if (nrow(rec) == 0) {
    return(bslib::card(bslib::card_header("Performance"), "No data."))
  }
  rec <- rec[1, ]
  perf_main <- rec$performance %||% "—"
  wind_txt <- if (!is.na(rec$wind) && nzchar(rec$wind)) rec$wind else "—"
  date_txt <- if (!is.na(rec$meet_date)) format(rec$meet_date, "%b %d, %Y") else "—"
  hist_df <- hist_df |>
    dplyr::filter(athlete_name == rec$athlete_name, school_clean == rec$school_clean, event == rec$event, gender == rec$gender) |>
    dplyr::arrange(season, meet_date)
  best_perf <- dplyr::case_when(
    rec$measure_type == "track" ~ safe_min(hist_df$performance_numeric),
    TRUE ~ safe_max(hist_df$performance_numeric)
  )
  best_perf_txt <- format_perf(best_perf, rec$measure_type)
  bslib::card(
    bslib::card_header(paste0(season_label, " Performance (Outdoor)")),
    shiny::fluidRow(
      shiny::column(4, shiny::div(class = "metric-mini", shiny::div(class = "metric-mini-label", ifelse(rec$measure_type == "track", "Time", "Mark")), shiny::div(class = "metric-mini-value", perf_main))),
      shiny::column(4, shiny::div(class = "metric-mini", shiny::div(class = "metric-mini-label", "Wind"), shiny::div(class = "metric-mini-value", ifelse(wind_txt == "—", "—", wind_txt)))),
      shiny::column(4, shiny::div(class = "metric-mini", shiny::div(class = "metric-mini-label", "Date"), shiny::div(class = "metric-mini-value", style = "font-size:1.25rem;", date_txt)))
    ),
    shiny::br(),
    bslib::card(bslib::card_header("Season-over-Season Progression"), plotly::plotlyOutput("t2_season_progression", height = "230px")),
    shiny::hr(style = "border-color:#1e4b79;"),
    shiny::fluidRow(
      shiny::column(4, shiny::div(class = "metric-mini", shiny::div(class = "metric-mini-label", "Personal Best"), shiny::div(class = "metric-mini-value", best_perf_txt))),
      shiny::column(4, shiny::div(class = "metric-mini", shiny::div(class = "metric-mini-label", "NCAA Rank"), shiny::div(class = "metric-mini-value", rec$rank %||% "—"))),
      shiny::column(4, shiny::div(class = "metric-mini", shiny::div(class = "metric-mini-label", "Seasons on List"), shiny::div(class = "metric-mini-value", rec$seasons_on_list %||% "—")))
    )
  )
}

school_ranking_ui <- function(df_event) {
  if (nrow(df_event) == 0) {
    return(bslib::card(bslib::card_header("School Ranking (Overall)"), "No rows."))
  }
  
  school_rank <- df_event |>
    dplyr::group_by(school_base) |>
    dplyr::summarise(
      readiness = safe_max(olympic_readiness_score),
      best_athlete = athlete_name[which.max(olympic_readiness_score)][1],
      .groups = "drop"
    ) |>
    dplyr::arrange(dplyr::desc(readiness), school_base) |>
    dplyr::slice_head(n = 10) |>
    dplyr::mutate(rank = dplyr::row_number())
  
  rows <- lapply(seq_len(nrow(school_rank)), function(i) {
    r <- school_rank[i, ]
    shiny::tags$tr(
      shiny::tags$td(class = ifelse(i == 1, "rank-gold", ""), r$rank),
      shiny::tags$td(class = ifelse(i == 1, "rank-gold", ""), r$school_base),
      shiny::tags$td(class = ifelse(i == 1, "score-gold", ""), sprintf("%.1f", r$readiness))
    )
  })
  
  bslib::card(
    bslib::card_header("School Ranking (Overall)"),
    shiny::tags$table(
      class = "school-rank-table",
      shiny::tags$thead(
        shiny::tags$tr(
          shiny::tags$th("Rank"),
          shiny::tags$th("School"),
          shiny::tags$th(style = "text-align:right;", "Olympic Readiness Score")
        )
      ),
      shiny::tags$tbody(rows)
    )
  )
}

breakdown_ui <- function(rec) {
  if (nrow(rec) == 0) {
    return(shiny::div(class = "breakdown-wrap", "No breakdown available."))
  }
  
  rec <- rec[1, ]
  
  perf_score <- round(dplyr::coalesce(rec$pipeline_score, 0), 0)
  pb_score <- round(100 - pmin(abs(dplyr::coalesce(rec$olympic_gap_pct, 0)) * 4, 100), 0)
  comp_score <- round(dplyr::coalesce(rec$rank_score, 0), 0)
  consist_score <- round(dplyr::coalesce(rec$avg_pipeline_score, rec$pipeline_score, 0), 0)
  exp_score <- round(dplyr::coalesce(rec$seasons_score, 40), 0)
  age_score <- dplyr::case_when(
    rec$class_year == "FR-1" ~ 88,
    rec$class_year == "SO-2" ~ 84,
    rec$class_year == "JR-3" ~ 80,
    rec$class_year == "SR-4" ~ 76,
    TRUE ~ 78
  )
  
  vals <- c(perf_score, pb_score, comp_score, consist_score, exp_score, age_score)
  titles <- c("Performance Trend", "Season Best vs PB", "Level of Competition", "Consistency", "Championship Experience", "Age Factor")
  icons <- c("↗", "◎", "👥", "▁▃▅▇", "🏆", "👤")
  
  donut_pct <- paste0(round(rec$olympic_readiness_score, 0), "%")
  
  items <- lapply(seq_along(vals), function(i) {
    shiny::div(
      class = "break-item",
      shiny::div(class = "break-icon", icons[i]),
      shiny::div(class = "break-title", titles[i]),
      shiny::div(class = "break-score", vals[i]),
      shiny::div(class = "break-grade", grade_word(vals[i]))
    )
  })
  
  donut_style <- paste0("background: conic-gradient(#6fd066 0% ", donut_pct, ", #16365a ", donut_pct, " 100%);")
  
  shiny::div(
    class = "breakdown-wrap",
    shiny::div(
      style = "font-family:'Barlow Condensed',sans-serif; font-size:1.8rem; text-transform:uppercase; letter-spacing:.05em; color:#f4f7fb; margin-bottom:10px;",
      paste0("Readiness Breakdown (", rec$athlete_name, ")")
    ),
    shiny::div(
      class = "breakdown-grid",
      shiny::div(
        class = "donut-box",
        shiny::div(class = "donut-circle", style = donut_style, round(rec$olympic_readiness_score, 1)),
        shiny::div(class = "donut-sub", shiny::HTML("Overall<br>Readiness"))
      ),
      items[[1]], items[[2]], items[[3]], items[[4]], items[[5]], items[[6]]
    )
  )
}

about_score_ui <- function() {
  shiny::div(
    class = "about-box",
    shiny::div(class = "about-title", "About the Score"),
    shiny::div(
      class = "about-text",
      "Olympic Readiness Score uses rank quality, benchmark gap, recency, multi-season presence, and trend indicators to make the event-level story easier to read. You can also switch to All Seasons to see athlete progression over time."
    ),
    shiny::div(class = "about-link", "Built from public TFRRS NCAA Division I Outdoor Qualifying Lists")
  )
}

# -----------------------------
# 5. UI
# -----------------------------
tab_candidate <- bslib::nav_panel(
  "🥇 Olympic Candidate Board",
  bslib::layout_sidebar(
    fillable = FALSE,
    sidebar = bslib::sidebar(
      title = "Filters",
      shiny::selectInput("t2_gender", "Gender", choices = c("Men", "Women"), selected = "Men"),
      shiny::selectInput(
        "t2_season",
        "Season",
        choices = c("All Seasons", sort(unique(athletes_live$season), decreasing = TRUE)),
        selected = "All Seasons"
      ),
      shiny::selectInput("t2_group", "Event Group", choices = c("All", sort(unique(athletes_live$event_group))), selected = "All"),
      shiny::selectInput("t2_event", "Event", choices = sort(unique(athletes_live$event)), selected = "100 Meters"),
      shiny::selectInput("t2_school", "School", choices = c("All", sort(unique(athletes_live$school_clean))), selected = "All"),
      shiny::selectInput("t2_class", "Class Year", choices = c("All", sort(unique(stats::na.omit(athletes_live$class_year)))), selected = "All"),
      shiny::sliderInput("t2_pipeline", "Min Pipeline Score", min = 0, max = 100, value = 0, step = 1),
      shiny::selectizeInput(
        "t2_athlete",
        "Search / Select Athlete",
        choices = NULL,
        selected = NULL,
        multiple = FALSE,
        options = list(
          placeholder = "Type an athlete name",
          maxOptions = 10000,
          create = FALSE
        )
      )
    ),
    shiny::fluidRow(
      shiny::column(4, shiny::uiOutput("t2_vb_candidates")),
      shiny::column(4, shiny::uiOutput("t2_vb_events")),
      shiny::column(4, shiny::uiOutput("t2_vb_avg_readiness"))
    ),
    shiny::fluidRow(
      shiny::column(4, shiny::uiOutput("t2_profile_card")),
      shiny::column(4, shiny::uiOutput("t2_performance_card")),
      shiny::column(4, shiny::uiOutput("t2_school_rankings"))
    ),
    shiny::fluidRow(
      shiny::column(8, shiny::uiOutput("t2_breakdown_card")),
      shiny::column(4, shiny::uiOutput("t2_about_card"))
    ),
    bslib::card(
      bslib::card_header("Event-Level Olympic Leaderboard"),
      DT::DTOutput("t2_candidate_table")
    )
  )
)

ui <- bslib::page_navbar(
  title = shiny::div(
    style = "font-family: 'Barlow Condensed', sans-serif; font-size: 1.45rem; font-weight: 700; letter-spacing: .06em; color: #27b1ff;",
    "🏅 CHASING GOLD"
  ),
  theme = app_theme,
  header = shiny::tags$style(custom_css),
  
  bslib::nav_panel(
    "🏃 Athlete Tracker",
    bslib::layout_sidebar(
      sidebar = bslib::sidebar(
        title = "Filters",
        shared_filters("t1")
      ),
      shiny::fluidRow(
        shiny::column(3, shiny::uiOutput("t1_vb_athletes")),
        shiny::column(3, shiny::uiOutput("t1_vb_schools")),
        shiny::column(3, shiny::uiOutput("t1_vb_t3")),
        shiny::column(3, shiny::uiOutput("t1_vb_avg"))
      ),
      bslib::card(bslib::card_header("Athlete / Relay Table"), DT::DTOutput("t1_table")),
      bslib::card(bslib::card_header("Pipeline Score Distribution"), plotly::plotlyOutput("t1_dist", height = "320px"))
    )
  ),
  
  tab_candidate,
  
  bslib::nav_panel(
    "🏫 Program View",
    bslib::layout_sidebar(
      sidebar = bslib::sidebar(
        title = "Filters",
        shared_filters("t3"),
        shiny::selectInput(
          "t3_metric", "School Metric",
          choices = c(
            "Average Pipeline Score" = "avg_pipeline",
            "Qualifier Count" = "athletes",
            "Tier 3 Count" = "tier3_count"
          ),
          selected = "avg_pipeline"
        )
      ),
      shiny::fluidRow(
        shiny::column(7, bslib::card(bslib::card_header("School Rankings"), plotly::plotlyOutput("t3_bar", height = "460px"))),
        shiny::column(5, bslib::card(bslib::card_header("Gender Mix by School"), plotly::plotlyOutput("t3_gender_mix", height = "460px")))
      ),
      bslib::card(bslib::card_header("School Summary Table"), DT::DTOutput("t3_table"))
    )
  ),
  
  bslib::nav_panel(
    "ℹ️ Data Notes",
    shiny::fluidPage(
      shiny::br(),
      bslib::card(
        bslib::card_header("What this app is showing"),
        shiny::div(
          style = "padding:16px; color:#dbe6f1; line-height:1.8;",
          shiny::HTML(
            paste0(
              "<b>Source:</b> public TFRRS outdoor qualifying-list pages.<br>",
              "<b>Years:</b> 2026, 2025, 2024, 2023.<br>",
              "<b>Coverage:</b> athletes/relays on those qualifying lists, not full rosters.<br>",
              "<b>Olympic board:</b> redesigned into a profile-style event dashboard with progression.<br>",
              "<b>Cache:</b> 12 hours."
            )
          )
        )
      )
    )
  ),
  
  bslib::nav_spacer(),
  bslib::nav_item(
    shiny::tags$small(
      style = "color:#6c87a2; padding-right:10px;",
      paste(
        "Rows loaded:", nrow(athletes_live),
        "| Schools:", dplyr::n_distinct(athletes_live$school_clean),
        "| Seasons:", paste(sort(unique(athletes_live$season), decreasing = TRUE), collapse = ", ")
      )
    )
  )
)

# -----------------------------
# 6. SERVER
# -----------------------------
server <- function(input, output, session) {
  
  for (prefix in c("t1", "t3")) {
    local({
      pfx <- prefix
      shiny::observe({
        group_choice  <- input[[paste0(pfx, "_group")]] %||% "All"
        gender_choice <- input[[paste0(pfx, "_gender")]] %||% "All"
        season_choice <- input[[paste0(pfx, "_season")]] %||% "All"
        
        available <- athletes_live
        
        if (season_choice != "All") available <- dplyr::filter(available, season == season_choice)
        if (group_choice != "All")  available <- dplyr::filter(available, event_group == group_choice)
        if (gender_choice != "All") available <- dplyr::filter(available, gender == gender_choice)
        
        events <- sort(unique(available$event))
        current <- isolate(input[[paste0(pfx, "_event")]]) %||% "All"
        selected <- if (current %in% c("All", events)) current else "All"
        
        shiny::updateSelectInput(
          session,
          paste0(pfx, "_event"),
          choices = c("All", events),
          selected = selected
        )
      })
    })
  }
  
  shiny::observe({
    d <- athletes_live |>
      dplyr::filter(gender == input$t2_gender)
    
    if (!is.null(input$t2_season) && input$t2_season != "All Seasons") d <- dplyr::filter(d, season == input$t2_season)
    if (!is.null(input$t2_group) && input$t2_group != "All") d <- dplyr::filter(d, event_group == input$t2_group)
    
    events <- sort(unique(d$event))
    if (length(events) == 0) events <- sort(unique(athletes_live$event))
    selected <- isolate(input$t2_event)
    if (is.null(selected) || !selected %in% events) selected <- events[1]
    shiny::updateSelectInput(session, "t2_event", choices = events, selected = selected)
  })
  
  d1 <- shiny::reactive(apply_filters(athletes_live, input, "t1"))
  d3 <- shiny::reactive(apply_filters(athletes_live, input, "t3"))
  
  d2_base <- shiny::reactive({
    d <- athletes_live |> dplyr::filter(gender == input$t2_gender)
    if (!is.null(input$t2_season) && input$t2_season != "All Seasons") d <- dplyr::filter(d, season == input$t2_season)
    if (!is.null(input$t2_group) && input$t2_group != "All") d <- dplyr::filter(d, event_group == input$t2_group)
    if (!is.null(input$t2_event) && nzchar(input$t2_event)) d <- dplyr::filter(d, event == input$t2_event)
    if (!is.null(input$t2_school) && input$t2_school != "All") d <- dplyr::filter(d, school_clean == input$t2_school)
    if (!is.null(input$t2_class) && input$t2_class != "All") d <- dplyr::filter(d, class_year == input$t2_class)
    if (!is.null(input$t2_pipeline)) d <- dplyr::filter(d, pipeline_score >= input$t2_pipeline)
    d
  })
  
  best_event_df <- shiny::reactive({
    d <- d2_base()
    if (nrow(d) == 0) return(d)
    d |> dplyr::arrange(dplyr::desc(olympic_readiness_score), rank, athlete_name)
  })
  
  shiny::observe({
    d <- best_event_df()

    if (nrow(d) == 0) {
      shiny::updateSelectizeInput(
        session,
        "t2_athlete",
        choices = character(0),
        selected = character(0),
        server = TRUE
      )
      return()
    }

    d_choices <- d |>
      dplyr::distinct(athlete_name, school_clean, event, gender, .keep_all = TRUE) |>
      dplyr::arrange(dplyr::desc(olympic_readiness_score), rank, athlete_name)

    vals <- paste(d_choices$athlete_name, d_choices$school_clean, d_choices$event, d_choices$gender, sep = "||")
    labs <- paste0(d_choices$athlete_name, " — ", d_choices$school_clean, " — ", d_choices$event)
    choices <- stats::setNames(vals, labs)

    current <- isolate(input$t2_athlete)
    selected <- if (!is.null(current) && length(current) == 1 && current %in% vals) current else vals[1]

    shiny::updateSelectizeInput(
      session,
      "t2_athlete",
      choices = choices,
      selected = selected,
      server = TRUE
    )
  })

  selected_candidate <- shiny::reactive({
    d <- best_event_df()
    if (nrow(d) == 0) return(dplyr::slice(d, 0))
    key <- input$t2_athlete
    if (!is.null(key) && length(key) == 1 && nzchar(key)) {
      parts <- strsplit(key, "\\|\\|")[[1]]
      if (length(parts) == 4) {
        chosen <- d |>
          dplyr::filter(athlete_name == parts[1], school_clean == parts[2], event == parts[3], gender == parts[4]) |>
          dplyr::arrange(dplyr::desc(olympic_readiness_score), rank, dplyr::desc(season))
        if (nrow(chosen) > 0) return(dplyr::slice(chosen, 1))
      }
    }
    dplyr::slice(d, 1)
  })
  
  output$t1_vb_athletes <- shiny::renderUI({
    make_value_box("Rows", nrow(d1()), "Athletes + relays in filter", "#27b1ff")
  })
  
  output$t1_vb_schools <- shiny::renderUI({
    make_value_box("Schools", dplyr::n_distinct(d1()$school_clean), "Programs in filter", "#16d3a5")
  })
  
  output$t1_vb_t3 <- shiny::renderUI({
    make_value_box(
      "Tier 3",
      sum(d1()$predicted_tier == "Tier 3 — National Podium", na.rm = TRUE),
      "National Podium tier",
      "#f0a20a"
    )
  })
  
  output$t1_vb_avg <- shiny::renderUI({
    avg <- if (nrow(d1()) > 0) round(mean(d1()$pipeline_score, na.rm = TRUE), 1) else 0
    make_value_box("Avg Pipeline", avg, "Score from rank, gap, recency", "#b58cff")
  })
  
  output$t1_table <- DT::renderDT({
    shiny::validate(shiny::need(nrow(d1()) > 0, "No rows match the current Athlete Tracker filters."))
    
    d1() |>
      dplyr::transmute(
        Athlete_or_Relay = ifelse(relay_flag, school_clean, athlete_name),
        Gender = gender,
        Season = season,
        School = school_clean,
        Class = class_year,
        Group = event_group,
        Event = event,
        Performance = performance,
        Meet = meet_name,
        Date = format(meet_date, "%Y-%m-%d"),
        Rank = rank,
        Pipeline = round(pipeline_score, 1),
        Gap_Pct = round(gap_from_leader_pct, 2),
        Tier = predicted_tier
      ) |>
      dplyr::arrange(desc(Pipeline), Rank) |>
      DT::datatable(
        rownames = FALSE,
        filter = "top",
        extensions = c("Buttons"),
        options = list(
          dom = "Bfrtip",
          buttons = c("csv", "excel"),
          pageLength = 20,
          scrollX = TRUE
        )
      )
  })
  
  output$t1_dist <- plotly::renderPlotly({
    shiny::validate(shiny::need(nrow(d1()) > 0, "No rows match the current Athlete Tracker filters."))
    
    p <- ggplot2::ggplot(d1(), ggplot2::aes(x = pipeline_score, fill = predicted_tier)) +
      ggplot2::geom_histogram(bins = 30, alpha = 0.9, color = "#07182b") +
      ggplot2::scale_fill_manual(values = c(
        "Tier 3 — National Podium" = "#f0a20a",
        "Tier 2 — NCAA Finals" = "#43b0e6",
        "Tier 1 — Qualifier" = "#19b282"
      )) +
      ggplot2::labs(x = "Pipeline Score", y = "Rows", fill = "Tier") +
      ggplot2::theme_minimal(base_family = "IBM Plex Sans") +
      ggplot2::theme(
        plot.background = ggplot2::element_rect(fill = "transparent", color = NA),
        panel.background = ggplot2::element_rect(fill = "transparent", color = NA),
        panel.grid = ggplot2::element_line(color = "#1e4b79"),
        text = ggplot2::element_text(color = "#dbe7f3"),
        axis.text = ggplot2::element_text(color = "#dbe7f3")
      )
    
    plotly::ggplotly(p, tooltip = c("x", "y", "fill")) |>
      plotly_dark()
  })
  
  output$t2_vb_candidates <- shiny::renderUI({
    make_value_box("Candidates", nrow(d2_base()), "Rows matching current Olympic filters", "#27b1ff")
  })
  
  output$t2_vb_events <- shiny::renderUI({
    make_value_box("Events", dplyr::n_distinct(d2_base()$event), "Olympic events represented", "#16d3a5")
  })
  
  output$t2_vb_avg_readiness <- shiny::renderUI({
    avg <- if (nrow(d2_base()) > 0) round(mean(d2_base()$olympic_readiness_score, na.rm = TRUE), 1) else 0
    make_value_box("Avg Readiness", avg, "Olympic readiness score", "#f0a20a")
  })
  
  output$t2_profile_card <- shiny::renderUI({
    profile_card_ui(selected_candidate())
  })
  
  output$t2_performance_card <- shiny::renderUI({
    rec <- selected_candidate()
    if (nrow(rec) == 0) return(bslib::card(bslib::card_header("Performance"), "No data."))
    
    hist_df <- athletes_live
    season_label <- "All Seasons"
    if (!is.null(input$t2_season) && input$t2_season != "All Seasons") {
      hist_df <- hist_df |>
        dplyr::filter(season == input$t2_season)
      season_label <- input$t2_season
    }
    
    performance_card_ui(rec, hist_df, season_label = season_label)
  })
  

  output$t2_season_progression <- plotly::renderPlotly({
    rec <- selected_candidate()
    shiny::req(nrow(rec) > 0)
    rec <- rec[1, ]
    hist_df <- athletes_live |>
      dplyr::filter(
        athlete_name == rec$athlete_name,
        school_clean == rec$school_clean,
        event == rec$event,
        gender == rec$gender,
        !is.na(season),
        !is.na(performance_numeric)
      )
    shiny::validate(
      shiny::need(nrow(hist_df) > 0, "No history available for this athlete."),
      shiny::need(dplyr::n_distinct(hist_df$season) >= 2, "Not enough multi-season history to show progression.")
    )
    season_progression <- hist_df |>
      dplyr::group_by(season) |>
      dplyr::summarise(
        best_perf = if (dplyr::first(measure_type) == "track") safe_min(performance_numeric) else safe_max(performance_numeric),
        best_label = format_perf(best_perf, dplyr::first(measure_type)),
        .groups = "drop"
      ) |>
      dplyr::arrange(season)
    p <- ggplot2::ggplot(
      season_progression,
      ggplot2::aes(x = season, y = best_perf, group = 1, text = paste0("Season: ", season, "<br>Best Performance: ", best_label))
    ) +
      ggplot2::geom_line(color = "#f0b114", linewidth = 1.2) +
      ggplot2::geom_point(color = "#f0b114", size = 3) +
      ggplot2::labs(x = "Season", y = ifelse(rec$measure_type == "track", "Best Time", "Best Mark")) +
      ggplot2::theme_minimal(base_family = "IBM Plex Sans") +
      ggplot2::theme(
        plot.background = ggplot2::element_rect(fill = "transparent", color = NA),
        panel.background = ggplot2::element_rect(fill = "transparent", color = NA),
        panel.grid = ggplot2::element_line(color = "#1e4b79"),
        text = ggplot2::element_text(color = "#dbe7f3"),
        axis.text = ggplot2::element_text(color = "#dbe7f3"),
        axis.title = ggplot2::element_text(color = "#dbe7f3")
      )
    plotly::ggplotly(p, tooltip = "text") |>
      plotly_dark()
  })
  
  output$t2_school_rankings <- shiny::renderUI({
    school_ranking_ui(best_event_df())
  })
  
  output$t2_breakdown_card <- shiny::renderUI({
    breakdown_ui(selected_candidate())
  })
  
  output$t2_about_card <- shiny::renderUI({
    about_score_ui()
  })
  
  output$t2_candidate_table <- DT::renderDT({
    d <- best_event_df()
    shiny::validate(shiny::need(nrow(d) > 0, "No rows match the current Olympic Candidate filters."))
    
    d |>
      dplyr::arrange(dplyr::desc(olympic_readiness_score), rank) |>
      dplyr::transmute(
        Athlete = athlete_name,
        School = school_clean,
        Gender = gender,
        Event = event,
        Season = season,
        Class = class_year,
        Performance = performance,
        Rank = rank,
        Pipeline = round(pipeline_score, 1),
        Tier1_Prob = paste0(round(100 * tier1_prob, 1), "%"),
        Tier2_Prob = paste0(round(100 * tier2_prob, 1), "%"),
        Tier3_Prob = paste0(round(100 * tier3_prob, 1), "%"),
        Olympic_Gap_Pct = round(olympic_gap_pct, 1),
        Seasons_On_List = seasons_on_list,
        Readiness = round(olympic_readiness_score, 1),
        Tier = olympic_candidate_tier
      ) |>
      DT::datatable(
        rownames = FALSE,
        filter = "top",
        extensions = c("Buttons"),
        options = list(
          dom = "Bfrtip",
          buttons = c("csv", "excel"),
          pageLength = 25,
          scrollX = TRUE
        )
      )
  })
  
  prog_summary <- shiny::reactive({
    d <- d3()
    
    if (nrow(d) == 0) {
      return(tibble::tibble(
        school = character(),
        athletes = integer(),
        avg_pipeline = numeric(),
        tier3_count = integer(),
        men_rows = integer(),
        women_rows = integer()
      ))
    }
    
    d |>
      dplyr::group_by(school_base) |>
      dplyr::summarise(
        athletes = dplyr::n(),
        avg_pipeline = round(mean(pipeline_score, na.rm = TRUE), 1),
        tier3_count = sum(predicted_tier == "Tier 3 — National Podium", na.rm = TRUE),
        men_rows = sum(gender == "Men", na.rm = TRUE),
        women_rows = sum(gender == "Women", na.rm = TRUE),
        .groups = "drop"
      ) |>
      dplyr::rename(school = school_base)
  })
  
  output$t3_bar <- plotly::renderPlotly({
    df <- prog_summary()
    shiny::validate(shiny::need(nrow(df) > 0, "No rows match the current Program View filters."))
    
    metric <- input$t3_metric %||% "avg_pipeline"
    
    show_df <- df |>
      dplyr::arrange(desc(.data[[metric]]), desc(athletes)) |>
      dplyr::slice_head(n = 20)
    
    p <- ggplot2::ggplot(
      show_df,
      ggplot2::aes(
        x = reorder(school, .data[[metric]]),
        y = .data[[metric]],
        text = paste0("School: ", school, "<br>Rows: ", athletes, "<br>Metric: ", .data[[metric]])
      )
    ) +
      ggplot2::geom_col(fill = "#43b0e6", alpha = 0.9) +
      ggplot2::coord_flip() +
      ggplot2::labs(x = NULL, y = metric) +
      ggplot2::theme_minimal(base_family = "IBM Plex Sans") +
      ggplot2::theme(
        plot.background = ggplot2::element_rect(fill = "transparent", color = NA),
        panel.background = ggplot2::element_rect(fill = "transparent", color = NA),
        panel.grid = ggplot2::element_line(color = "#1e4b79"),
        text = ggplot2::element_text(color = "#dbe7f3"),
        axis.text = ggplot2::element_text(color = "#dbe7f3")
      )
    
    plotly::ggplotly(p, tooltip = "text") |>
      plotly_dark()
  })
  
  output$t3_gender_mix <- plotly::renderPlotly({
    d <- d3()
    shiny::validate(shiny::need(nrow(d) > 0, "No rows match the current Program View filters."))
    
    school_totals <- d |>
      dplyr::count(school_base, name = "total") |>
      dplyr::arrange(desc(total)) |>
      dplyr::slice_head(n = 15)
    
    mix <- d |>
      dplyr::count(school_base, gender, name = "n") |>
      dplyr::inner_join(school_totals, by = "school_base")
    
    p <- ggplot2::ggplot(
      mix,
      ggplot2::aes(
        x = reorder(school_base, total),
        y = n,
        fill = gender,
        text = paste0("School: ", school_base, "<br>", gender, ": ", n)
      )
    ) +
      ggplot2::geom_col(position = "stack", alpha = 0.9) +
      ggplot2::coord_flip() +
      ggplot2::labs(x = NULL, y = "Rows", fill = "Gender") +
      ggplot2::theme_minimal(base_family = "IBM Plex Sans") +
      ggplot2::theme(
        plot.background = ggplot2::element_rect(fill = "transparent", color = NA),
        panel.background = ggplot2::element_rect(fill = "transparent", color = NA),
        panel.grid = ggplot2::element_line(color = "#1e4b79"),
        text = ggplot2::element_text(color = "#dbe7f3"),
        axis.text = ggplot2::element_text(color = "#dbe7f3")
      )
    
    plotly::ggplotly(p, tooltip = "text") |>
      plotly_dark()
  })
  
  output$t3_table <- DT::renderDT({
    df <- prog_summary()
    shiny::validate(shiny::need(nrow(df) > 0, "No rows match the current Program View filters."))
    
    df |>
      dplyr::arrange(desc(avg_pipeline), desc(athletes)) |>
      dplyr::rename(
        School = school,
        Rows = athletes,
        Avg_Pipeline = avg_pipeline,
        Tier3_Count = tier3_count,
        Men = men_rows,
        Women = women_rows
      ) |>
      DT::datatable(
        rownames = FALSE,
        extensions = c("Buttons"),
        options = list(
          dom = "Bfrtip",
          buttons = c("csv", "excel"),
          pageLength = 25,
          scrollX = TRUE
        )
      )
  })
}

# -----------------------------
# 7. RUN APP
# -----------------------------
shiny::shinyApp(ui = ui, server = server)