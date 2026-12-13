#!/usr/bin/env Rscript
# ==============================================================================
# WoSo.Live — 2027 Women's World Cup Simulator Static Web Asset Exporter
# ==============================================================================
# Extracts exact Poisson GLM and Ordered Logit (polr) parameters, team rankings,
# UEFA rankings, alias mappings, precomputed Monte Carlo odds, and declarative
# tournament rules into quarto_site/data/wwc/wwc_payload.json.
#
# Modes:
#   --refit-live       Refit WWR Elo + Ordered Logit and Time-Weighted Poisson
#                      GLM directly from martj42 + FIFA API v3 supplement CSV.
#   --qs2=<path>       Extract pre-fitted models from wwc_app_data.qs2.
#   --refresh-models   Re-source legacy womens_international_rankings.R -> .qs2.
#   --force            Force model refit even if corpus & config are unchanged.
#   --cache-dir=<dir>  Directory for raw CSV caches (default: <woso>/data/wwc_cache).
#
# Usage (from quarto_site directory):
#   Rscript scripts/export_wwc_web_assets.R --refit-live
#   Rscript scripts/export_wwc_web_assets.R --qs2=C:/path/to/wwc_app_data.qs2
# ==============================================================================

suppressPackageStartupMessages({
  library(qs2)
  library(dplyr)
  library(tidyr)
  library(readr)
  library(stringr)
  library(lubridate)
  library(MASS)
  library(jsonlite)
  library(httr)
})

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0L) b else a

# --- 1. CLI & PATH RESOLUTION ---
args <- commandArgs(trailingOnly = FALSE)
file_arg <- grep("^--file=", args, value = TRUE)
script_path <- if (length(file_arg) > 0) normalizePath(sub("^--file=", "", file_arg[1]), winslash = "/", mustWork = FALSE) else ""
script_dir <- if (nzchar(script_path)) dirname(script_path) else getwd()

trailing <- commandArgs(trailingOnly = TRUE)
get_arg <- function(prefix) {
  hit <- grep(paste0("^", prefix, "="), trailing, value = TRUE)
  if (length(hit) > 0) sub(paste0("^", prefix, "="), "", hit[1]) else ""
}
has_flag <- function(flag) {
  any(trailing == flag)
}

resolve_quarto_dir <- function() {
  wd <- normalizePath(getwd(), winslash = "/", mustWork = FALSE)
  if (file.exists(file.path(wd, "_quarto.yml"))) return(wd)
  if (file.exists(file.path(wd, "quarto_site", "_quarto.yml"))) return(file.path(wd, "quarto_site"))
  if (nzchar(script_dir)) {
    cand <- normalizePath(dirname(script_dir), winslash = "/", mustWork = FALSE)
    if (file.exists(file.path(cand, "_quarto.yml"))) return(cand)
  }
  return(wd)
}

quarto_dir <- resolve_quarto_dir()
woso_root <- dirname(quarto_dir)

out_dir_arg <- get_arg("--out-dir")
out_dir <- if (nzchar(out_dir_arg)) out_dir_arg else file.path(quarto_dir, "data", "wwc")
if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)

cache_dir_arg <- get_arg("--cache-dir")
cache_dir <- if (nzchar(cache_dir_arg)) cache_dir_arg else file.path(woso_root, "data", "wwc_cache")
if (!dir.exists(cache_dir)) dir.create(cache_dir, recursive = TRUE)

config_arg <- get_arg("--config")
config_path <- if (nzchar(config_arg)) config_arg else file.path(out_dir, "wwc_config.json")
out_json_path <- file.path(out_dir, "wwc_payload.json")

refit_live <- has_flag("--refit-live")
force_refit <- has_flag("--force")
refresh_models <- has_flag("--refresh-models")
source_arg <- get_arg("--source")
qs2_arg <- get_arg("--qs2")
env_qs2 <- Sys.getenv("WOSO_WWC_QS2", "")

cat(sprintf("[WWC Exporter] Output directory: %s\n", out_dir))

# --- 2. LOAD OR INITIALIZE DECLARATIVE CONFIG ---
default_uefa_rankings <- list(
  "England" = 1L, "Norway" = 2L, "Netherlands" = 3L, "Italy" = 4L, "Republic of Ireland" = 5L,
  "Sweden" = 6L, "Iceland" = 7L, "Austria" = 8L, "Slovenia" = 9L,
  "Poland" = 10L, "Serbia" = 11L, "Ukraine" = 12L, "Switzerland" = 13L, "Scotland" = 14L,
  "Wales" = 15L, "Portugal" = 16L, "Belgium" = 17L, "Czech Republic" = 18L,
  "Finland" = 19L, "Northern Ireland" = 20L, "Turkey" = 21L, "Slovakia" = 22L,
  "Israel" = 23L, "Albania" = 24L, "Romania" = 25L, "Greece" = 26L, "Belarus" = 27L,
  "Hungary" = 28L, "Croatia" = 29L, "Kosovo" = 30L, "Lithuania" = 31L, "Kazakhstan" = 32L
)

default_config <- function() {
  list(
    schema_version = 2L,
    tournament_title = "2027 Women's World Cup Simulator",
    as_of_label = "Post-WAFCON 2026 Cycle",
    host_team = "Brazil",
    fallback_lambda = 1.25,
    fallback_wwr = 1300,
    aliases = list(
      "China PR" = "China",
      "South Korea" = "Korea Republic",
      "North Korea" = "Korea DPR",
      "DPR Korea" = "North Korea",
      "Taiwan" = "Chinese Taipei",
      "Chinese Taipei" = "Taiwan",
      "Czechia" = "Czech Republic",
      "Cabo Verde" = "Cape Verde",
      "Côte d'Ivoire" = "Ivory Coast",
      "Ireland" = "Republic of Ireland",
      "Türkiye" = "Turkey"
    ),
    uefa_rankings = default_uefa_rankings,
    confed_teams = list(
      AFC = list("Japan", "Australia", "China PR", "China", "South Korea", "Korea Republic", "North Korea", "Korea DPR", "DPR Korea", "Philippines", "Taiwan", "Chinese Taipei", "Uzbekistan"),
      CAF = list("Morocco", "Algeria", "Senegal", "Kenya", "South Africa", "Ivory Coast", "Burkina Faso", "Tanzania", "Nigeria", "Zambia", "Egypt", "Malawi", "Ghana", "Cameroon", "Mali", "Cape Verde"),
      CONCACAF = list("United States", "El Salvador", "Jamaica", "Costa Rica", "Canada", "Panama", "Mexico", "Haiti"),
      CONMEBOL = list("Brazil", "Colombia", "Argentina", "Ecuador", "Venezuela"),
      OFC = list("New Zealand", "Papua New Guinea"),
      UEFA_EXTRA = list("Denmark", "France", "Germany", "Spain", "Turkey", "Türkiye", "Czechia")
    ),
    direct_qualifiers = list(
      host = list("Brazil"),
      afc = list("Japan", "Australia", "China PR", "South Korea", "North Korea", "Philippines"),
      ofc = list("New Zealand"),
      conmebol = list("Colombia", "Argentina"),
      uefa_direct = list("Denmark", "France", "Germany", "Spain")
    ),
    caf = list(
      label = "CAF 2026 WAFCON",
      window = "July-August 2026",
      status = "completed",
      host = "Morocco",
      note = "Settled at 2026 WAFCON (Morocco): Algeria, Morocco, Cameroon, and Malawi qualified directly; Ghana and South Africa advanced to the Inter-Confederation Play-offs.",
      direct = list("Algeria", "Morocco", "Cameroon", "Malawi"),
      playoff = list("Ghana", "South Africa"),
      groups = list(
        A = list("Morocco", "Algeria", "Senegal", "Kenya"),
        B = list("South Africa", "Ivory Coast", "Burkina Faso", "Tanzania"),
        C = list("Nigeria", "Zambia", "Egypt", "Malawi"),
        D = list("Ghana", "Cameroon", "Mali", "Cape Verde")
      )
    ),
    uefa = list(
      label = "UEFA Play-offs",
      window = "October-December 2026",
      status = "upcoming",
      two_legged = TRUE,
      direct = NULL,
      playoff = NULL,
      r1_path1 = list(
        list("Lithuania", "Sweden"),
        list("Romania", "Norway"),
        list("Greece", "England"),
        list("Croatia", "Iceland"),
        list("Kazakhstan", "Republic of Ireland"),
        list("Kosovo", "Austria"),
        list("Hungary", "Netherlands"),
        list("Belarus", "Italy")
      ),
      r1_path2 = list(
        list("Albania", "Wales"),
        list("Turkey", "Slovenia"),
        list("Slovakia", "Ukraine"),
        list("Israel", "Switzerland"),
        list("Belgium", "Poland"),
        list("Czech Republic", "Scotland"),
        list("Northern Ireland", "Portugal"),
        list("Finland", "Serbia")
      ),
      r2_pairings = list(list(2L, 2L), list(7L, 7L), list(6L, 3L), list(0L, 1L), list(3L, 5L), list(5L, 0L), list(4L, 4L), list(1L, 6L))
    ),
    concacaf = list(
      label = "CONCACAF W Championship",
      window = "November-December 2026",
      status = "upcoming",
      host = "United States",
      direct = NULL,
      playoff = NULL,
      final_winner = NULL,
      qf = list(
        list("United States", "El Salvador"),
        list("Canada", "Panama"),
        list("Mexico", "Haiti"),
        list("Jamaica", "Costa Rica")
      ),
      sf_pairings = list(list(0L, 3L), list(1L, 2L)),
      pi_pairings = list(list(0L, 3L), list(1L, 2L))
    ),
    inter_confed = list(
      label = "Inter-Confederation Play-offs",
      window = "Nov-Dec 2026 & Feb 2027",
      status = "upcoming",
      afc = list("Chinese Taipei", "Uzbekistan"),
      conmebol = list("Ecuador", "Venezuela"),
      ofc = "Papua New Guinea",
      prelim_schedule = list(
        list(0L, 3L), list(1L, 4L), list(2L, 5L),
        list(4L, 0L), list(1L, 2L), list(3L, 5L),
        list(3L, 1L), list(0L, 5L), list(4L, 2L)
      ),
      prelim_advancers = NULL,
      qualifiers = NULL
    ),
    draw_rules = list(
      groups = list("A", "B", "C", "D", "E", "F", "G", "H"),
      host_group = "A",
      uefa_min_per_group = 1L,
      uefa_max_per_group = 2L,
      non_uefa_max_per_group = 1L,
      max_retries = 200L
    ),
    wwc_final = list(
      status = "upcoming",
      pots = NULL,
      groups = NULL,
      knockout_order = list(
        list("A1", "B2"), list("C1", "D2"), list("E1", "F2"), list("G1", "H2"),
        list("B1", "A2"), list("D1", "C2"), list("F1", "E2"), list("H1", "G2")
      )
    )
  )
}

if (file.exists(config_path)) {
  config <- jsonlite::fromJSON(config_path, simplifyVector = FALSE)
  cat(sprintf("[WWC Exporter] Loaded config: %s\n", config_path))
} else {
  config <- default_config()
  jsonlite::write_json(config, config_path, auto_unbox = TRUE, pretty = TRUE, null = "null")
  cat(sprintf("[WWC Exporter] Wrote default config: %s\n", config_path))
}

existing_payload <- NULL
if (file.exists(out_json_path)) {
  existing_payload <- tryCatch(jsonlite::fromJSON(out_json_path, simplifyVector = FALSE), error = function(e) NULL)
}

# --- 3. LIVE MODEL REFIT HELPERS (MARTJ42 + FIFA API V3 SUPPLEMENT) ---
fetch_csv_with_cache <- function(url, cache_file) {
  ok <- tryCatch({
    resp <- httr::GET(url, httr::user_agent("WoSoLive-WWC-Exporter/2.0"), httr::timeout(30))
    if (httr::status_code(resp) == 200L) {
      raw_txt <- httr::content(resp, as = "text", encoding = "UTF-8")
      if (nzchar(raw_txt) && grepl("date", raw_txt, fixed = TRUE)) {
        tmp_f <- paste0(cache_file, ".", Sys.getpid(), ".tmp")
        writeBin(charToRaw(enc2utf8(raw_txt)), tmp_f)
        file.rename(tmp_f, cache_file)
        TRUE
      } else {
        FALSE
      }
    } else {
      FALSE
    }
  }, error = function(e) FALSE)

  if (!ok && !file.exists(cache_file)) {
    stop(sprintf("Failed to fetch %s and no cached copy exists at %s", url, cache_file))
  }
  if (!ok) {
    cat(sprintf("[WWC Exporter] Network fetch failed for %s; using cached %s\n", basename(url), cache_file))
  }
  readr::read_csv(cache_file, show_col_types = FALSE)
}

get_wwr_k <- function(tournament) {
  dplyr::case_when(
    stringr::str_detect(tournament, "FIFA World Cup|Olympic") ~ 60,
    stringr::str_detect(tournament, "Qualifier|Continental|qualification") ~ 45,
    tournament == "Friendly" ~ 15,
    TRUE ~ 30
  )
}

get_wwr_s_act <- function(gd, loser_goals, is_shootout_win = FALSE) {
  if (is_shootout_win) return(c(0.75, 0.50))
  if (gd == 0) {
    draw_pcts <- c(0.47, 0.50, 0.51, 0.52, 0.525, 0.53)
    idx <- min(loser_goals + 1L, 6L)
    return(c(draw_pcts[idx], draw_pcts[idx]))
  }
  losing_pcts_matrix <- matrix(c(
    0.15, 0.08, 0.04, 0.03, 0.02, 0.01,
    0.16, 0.089, 0.048, 0.037, 0.026, 0.015,
    0.17, 0.098, 0.056, 0.044, 0.032, 0.02,
    0.18, 0.107, 0.064, 0.051, 0.038, 0.025,
    0.19, 0.116, 0.072, 0.058, 0.044, 0.03,
    0.20, 0.125, 0.08, 0.065, 0.05, 0.035
  ), nrow = 6, byrow = TRUE)
  row_idx <- min(loser_goals + 1L, 6L)
  col_idx <- min(gd, 6L)
  loser_pct <- losing_pcts_matrix[row_idx, col_idx]
  c(1 - loser_pct, loser_pct)
}

run_wwr_tracking <- function(df) {
  ratings <- new.env(hash = TRUE)
  init_rating <- 1300
  get_rtg <- function(team) {
    if (exists(team, envir = ratings, inherits = FALSE)) get(team, envir = ratings, inherits = FALSE) else init_rating
  }
  n <- nrow(df)
  df$home_rating_before <- numeric(n)
  df$away_rating_before <- numeric(n)

  h_teams <- df$home_team
  a_teams <- df$away_team
  neutrals <- as.logical(df$neutral)
  is_draws <- df$is_draw
  winners <- df$winner
  m_winners <- df$match_winner
  gds <- df$gd
  l_goals <- df$loser_goals
  ks <- get_wwr_k(df$tournament)

  for (i in seq_len(n)) {
    h_team <- h_teams[i]
    a_team <- a_teams[i]
    r_home <- get_rtg(h_team)
    r_away <- get_rtg(a_team)
    df$home_rating_before[i] <- r_home
    df$away_rating_before[i] <- r_away

    h_adj <- if (isTRUE(neutrals[i])) 0 else 100
    s_exp_home <- 1 / (1 + 10^((r_away - (r_home + h_adj)) / 400))
    s_exp_away <- 1 - s_exp_home

    is_shootout <- isTRUE(is_draws[i]) && !is.na(winners[i])
    s_act <- get_wwr_s_act(gds[i], l_goals[i], is_shootout)
    if (!is_shootout && identical(m_winners[i], a_team)) s_act <- rev(s_act)
    if (is_shootout && identical(winners[i], a_team)) s_act <- rev(s_act)

    k <- ks[i]
    assign(h_team, r_home + k * (s_act[1] - s_exp_home), envir = ratings)
    assign(a_team, r_away + k * (s_act[2] - s_exp_away), envir = ratings)
  }
  list(env = ratings, history = df)
}

refit_international_models <- function(cache_dir, config, existing_payload, force_refit = FALSE) {
  url_results <- "https://raw.githubusercontent.com/martj42/womens-international-results/master/results.csv"
  url_shootouts <- "https://raw.githubusercontent.com/martj42/womens-international-results/master/shootouts.csv"

  df_martj <- fetch_csv_with_cache(url_results, file.path(cache_dir, "martj42_results.csv")) %>%
    dplyr::mutate(
      date = lubridate::ymd(as.character(date)),
      home_score = suppressWarnings(as.numeric(home_score)),
      away_score = suppressWarnings(as.numeric(away_score)),
      neutral = as.logical(neutral)
    ) %>%
    dplyr::filter(!is.na(date), !is.na(home_score), !is.na(away_score))

  df_shootouts <- fetch_csv_with_cache(url_shootouts, file.path(cache_dir, "martj42_shootouts.csv")) %>%
    dplyr::mutate(date = lubridate::ymd(as.character(date))) %>%
    dplyr::filter(!is.na(date)) %>%
    dplyr::select(date, home_team, away_team, winner)

  # Load incremental FIFA API v3 senior women's supplement (without duplicating martj42)
  supp_path <- file.path(cache_dir, "fifa_intl_supplement.csv")
  n_supp_used <- 0L
  df_supp_clean <- tibble::tibble()
  if (file.exists(supp_path)) {
    df_supp_raw <- readr::read_csv(supp_path, show_col_types = FALSE)
    if (nrow(df_supp_raw) > 0L) {
      df_supp_raw <- df_supp_raw %>%
        dplyr::mutate(
          date = lubridate::ymd(as.character(date)),
          home_score = suppressWarnings(as.numeric(home_score)),
          away_score = suppressWarnings(as.numeric(away_score)),
          neutral = as.logical(neutral)
        ) %>%
        dplyr::filter(!is.na(date), !is.na(home_score), !is.na(away_score))

      # Timezone-safe deduplication: drop any FIFA row whose unordered pair matches martj42 within +/- 1 day
      martj_recent <- df_martj %>%
        dplyr::filter(date >= as.Date("2026-09-25")) %>%
        dplyr::transmute(
          m_date = date,
          p_lo = pmin(as.character(home_team), as.character(away_team)),
          p_hi = pmax(as.character(home_team), as.character(away_team))
        ) %>%
        dplyr::distinct()

      df_supp_tagged <- df_supp_raw %>%
        dplyr::mutate(
          p_lo = pmin(as.character(home_team), as.character(away_team)),
          p_hi = pmax(as.character(home_team), as.character(away_team))
        )

      if (nrow(martj_recent) > 0L) {
        dup_ids <- df_supp_tagged %>%
          dplyr::inner_join(martj_recent, by = c("p_lo", "p_hi"), relationship = "many-to-many") %>%
          dplyr::filter(abs(as.numeric(date - m_date)) <= 1) %>%
          dplyr::pull(id_match)
        df_supp_dedup <- df_supp_tagged %>% dplyr::filter(!(id_match %in% dup_ids))
      } else {
        df_supp_dedup <- df_supp_tagged
      }

      n_supp_used <- nrow(df_supp_dedup)
      if (n_supp_used > 0L) {
        df_supp_clean <- df_supp_dedup %>%
          dplyr::select(date, home_team, away_team, home_score, away_score, tournament, city, country, neutral)

        if ("shootout_winner" %in% names(df_supp_dedup)) {
          supp_so <- df_supp_dedup %>%
            dplyr::filter(!is.na(shootout_winner), nzchar(trimws(as.character(shootout_winner)))) %>%
            dplyr::transmute(date, home_team, away_team, winner = as.character(shootout_winner))
          if (nrow(supp_so) > 0L) {
            df_shootouts <- dplyr::bind_rows(df_shootouts, supp_so) %>%
              dplyr::distinct(date, home_team, away_team, .keep_all = TRUE)
          }
        }
      }
    }
  }

  df_results <- dplyr::bind_rows(df_martj, df_supp_clean) %>%
    dplyr::distinct(date, home_team, away_team, home_score, away_score, .keep_all = TRUE)

  df_names <- tibble::tribble(
    ~former_name,     ~current_name,
    "West Germany",   "Germany",
    "Soviet Union",   "Russia",
    "Yugoslavia",     "Serbia",
    "Czechoslovakia", "Czech Republic",
    "German DR",      "Germany",
    "Zaire",          "DR Congo"
  )
  map_country_names <- function(team_vector) {
    mapped <- df_names$current_name[match(team_vector, df_names$former_name)]
    ifelse(is.na(mapped), team_vector, mapped)
  }

  df_clean <- df_results %>%
    dplyr::mutate(
      home_team = map_country_names(as.character(home_team)),
      away_team = map_country_names(as.character(away_team))
    ) %>%
    dplyr::left_join(df_shootouts, by = c("date", "home_team", "away_team")) %>%
    dplyr::filter(date >= as.Date("2017-01-01")) %>%
    dplyr::mutate(
      is_draw = home_score == away_score,
      match_winner = dplyr::case_when(
        home_score > away_score ~ home_team,
        away_score > home_score ~ away_team,
        is_draw & !is.na(winner) ~ winner,
        TRUE ~ "Draw"
      ),
      outcome = dplyr::case_when(
        home_score > away_score ~ "HomeWin",
        home_score < away_score ~ "AwayWin",
        TRUE ~ "Draw"
      ),
      outcome = factor(outcome, levels = c("AwayWin", "Draw", "HomeWin")),
      gd = abs(home_score - away_score),
      loser_goals = ifelse(home_score > away_score, away_score, home_score)
    ) %>%
    dplyr::arrange(date) %>%
    tidyr::drop_na(home_score, away_score)

  max_date_str <- as.character(max(df_clean$date))
  corpus_fp <- sprintf(
    "%d|%s|%d|%d",
    nrow(df_clean),
    max_date_str,
    as.integer(sum(df_clean$home_score + df_clean$away_score)),
    n_supp_used
  )

  # Skip refit cleanly if corpus fingerprint AND config (excluding sync timestamp) match existing payload
  if (!force_refit && !is.null(existing_payload) && !is.null(existing_payload$meta)) {
    prev_fp <- existing_payload$meta$corpus_fingerprint %||% ""
    prev_cfg_obj <- existing_payload$config
    curr_cfg_obj <- config
    if (is.list(prev_cfg_obj)) prev_cfg_obj$last_results_sync_utc <- NULL
    if (is.list(curr_cfg_obj)) curr_cfg_obj$last_results_sync_utc <- NULL
    prev_cfg <- jsonlite::toJSON(prev_cfg_obj, auto_unbox = TRUE, null = "null")
    curr_cfg <- jsonlite::toJSON(curr_cfg_obj, auto_unbox = TRUE, null = "null")
    if (identical(as.character(prev_fp), corpus_fp) && identical(as.character(prev_cfg), as.character(curr_cfg))) {
      cat(sprintf("[WWC Exporter] Up-to-date (corpus=%s, config unchanged). Skipping refit.\n", corpus_fp))
      return(list(skipped = TRUE))
    }
  }

  cat(sprintf(
    "[WWC Exporter] Refitting WWR + Poisson GLM on %d matches (max_date=%s, fifa_supplement=%d)...\n",
    nrow(df_clean), max_date_str, n_supp_used
  ))

  # Model 1: Refined FIFA WWR + Ordered Logit (MASS::polr calibrated on pre-2023 WWC split)
  split_date <- as.Date("2023-07-01")
  df_train <- df_clean %>% dplyr::filter(date < split_date)
  wwr_train_out <- run_wwr_tracking(df_train)
  df_train_wwr <- wwr_train_out$history %>%
    dplyr::mutate(rating_diff_adj = home_rating_before - away_rating_before + ifelse(neutral, 0, 100))
  wwr_logit_model <- MASS::polr(outcome ~ rating_diff_adj, data = df_train_wwr)

  wwr_full_out <- run_wwr_tracking(df_clean)
  wwr_full_env <- wwr_full_out$env
  df_rankings_wwr <- tibble::tibble(
    Team = names(wwr_full_env),
    WWR_Rating = as.numeric(as.list(wwr_full_env))
  ) %>%
    dplyr::arrange(dplyr::desc(WWR_Rating)) %>%
    dplyr::mutate(Rank = dplyr::row_number()) %>%
    dplyr::select(Rank, Team, WWR_Rating)

  # Model 2: Time-Weighted Poisson GLM (xi = 0.0018)
  non_fifa_blacklist <- c(
    "Sápmi", "Basque Country", "Catalonia", "Brittany", "Corsica",
    "Isle of Man", "Jersey", "Guernsey", "Åland", "Greenland",
    "Northern Cyprus", "Menorca", "Isle of Wight", "Falkland Islands",
    "Hitra", "Saare County", "Rhodes", "Frøya", "Gotland", "Western Isles",
    "Ynys Môn", "Hawaii", "Galicia", "Andalusia"
  )
  team_stats_full <- dplyr::bind_rows(
    df_clean %>% dplyr::select(team = home_team, scored = home_score, conceded = away_score),
    df_clean %>% dplyr::select(team = away_team, scored = away_score, conceded = home_score)
  ) %>%
    dplyr::group_by(team) %>%
    dplyr::summarise(
      matches = dplyr::n(),
      total_scored = sum(scored),
      total_conceded = sum(conceded),
      .groups = "drop"
    ) %>%
    dplyr::filter(matches >= 5, total_scored > 0, total_conceded > 0, !(team %in% non_fifa_blacklist))

  valid_teams_full <- team_stats_full$team
  df_long_full <- dplyr::bind_rows(
    df_clean %>%
      dplyr::filter(home_team %in% valid_teams_full & away_team %in% valid_teams_full) %>%
      dplyr::select(date, team = home_team, opponent = away_team, goals = home_score) %>%
      dplyr::mutate(home_adv = 1),
    df_clean %>%
      dplyr::filter(home_team %in% valid_teams_full & away_team %in% valid_teams_full) %>%
      dplyr::select(date, team = away_team, opponent = home_team, goals = away_score) %>%
      dplyr::mutate(home_adv = 0)
  ) %>%
    tidyr::drop_na(goals)

  shared_levels_full <- sort(unique(c(df_long_full$team, df_long_full$opponent)))
  df_long_full$team <- factor(df_long_full$team, levels = shared_levels_full)
  df_long_full$opponent <- factor(df_long_full$opponent, levels = shared_levels_full)

  xi_param <- 0.0018
  max_full_date <- max(df_long_full$date)
  df_long_full <- df_long_full %>%
    dplyr::mutate(
      days_ago = as.numeric(max_full_date - date),
      time_weight = exp(-xi_param * days_ago)
    )

  fit_poisson_full <- stats::glm(
    goals ~ team + opponent + home_adv,
    family = stats::poisson(link = "log"),
    data = df_long_full,
    weights = time_weight
  )

  coefs <- stats::coef(fit_poisson_full)
  ref_team <- shared_levels_full[1]
  df_rankings_adv <- tibble::tibble(Team = shared_levels_full) %>%
    dplyr::mutate(
      Attack = vapply(Team, function(t) {
        if (t == ref_team) 0 else {
          val <- coefs[paste0("team", t)]
          if (is.na(val)) 0 else as.numeric(val)
        }
      }, numeric(1)),
      Defense_Weakness = vapply(Team, function(t) {
        if (t == ref_team) 0 else {
          val <- coefs[paste0("opponent", t)]
          if (is.na(val)) 0 else as.numeric(val)
        }
      }, numeric(1)),
      Net_Strength = Attack - Defense_Weakness
    ) %>%
    dplyr::arrange(dplyr::desc(Net_Strength)) %>%
    dplyr::mutate(Rank = dplyr::row_number()) %>%
    dplyr::select(Rank, Team, Net_Strength, Attack, Defense_Weakness)

  uefa_src <- config$uefa_rankings %||% existing_payload$uefa_rankings %||% default_uefa_rankings
  uefa_vec <- setNames(as.integer(unlist(uefa_src)), names(uefa_src))

  list(
    skipped = FALSE,
    source_mode = "live_refit",
    source_label = "martj42+fifa_api_v3",
    model_data_max_date = max_date_str,
    n_intl_matches = nrow(df_clean),
    n_fifa_supplement_matches = n_supp_used,
    corpus_fingerprint = corpus_fp,
    wwc_payload = list(
      df_master_probs = NULL,
      df_champs = NULL,
      lookups = list(),
      df_rankings_wwr = df_rankings_wwr,
      df_rankings_adv = df_rankings_adv,
      wwr_full_env = wwr_full_env,
      wwr_logit_model = wwr_logit_model,
      fit_poisson_full = fit_poisson_full,
      shared_levels_full = shared_levels_full,
      uefa_rankings = uefa_vec
    )
  )
}

# --- 4. ACQUIRE MODEL OBJECTS ---
source_mode <- "qs2"
qs2_path <- ""
model_data_max_date <- NULL
n_intl_matches <- NULL
n_fifa_supplement_matches <- NULL
corpus_fingerprint <- NULL

if (refit_live) {
  refit_res <- refit_international_models(cache_dir, config, existing_payload, force_refit = force_refit)
  if (isTRUE(refit_res$skipped)) {
    quit(save = "no", status = 0L)
  }
  wwc_payload <- refit_res$wwc_payload
  source_mode <- refit_res$source_mode
  qs2_path <- refit_res$source_label
  model_data_max_date <- refit_res$model_data_max_date
  n_intl_matches <- refit_res$n_intl_matches
  n_fifa_supplement_matches <- refit_res$n_fifa_supplement_matches
  corpus_fingerprint <- refit_res$corpus_fingerprint
} else {
  qs2_candidates <- unique(c(
    if (nzchar(qs2_arg)) qs2_arg else NULL,
    if (nzchar(env_qs2)) env_qs2 else NULL,
    file.path(quarto_dir, "data", "wwc_app_data.qs2"),
    file.path(quarto_dir, "wwc_app_data.qs2"),
    file.path(dirname(quarto_dir), "wwc_app_data.qs2"),
    "C:/Users/iflem/Documents/Work/WWC_App/wwc_app_data.qs2",
    "C:/Users/iflem/Documents/Work/wwc_app/wwc_app_data.qs2",
    "C:/Users/iflem/Documents/Work/WWC/wwc_app_data.qs2",
    "C:/Users/iflem/Documents/Work/WWC_Simulator/wwc_app_data.qs2",
    "C:/Users/iflem/OneDrive/Documents/Work/WWC_App/wwc_app_data.qs2",
    "C:/Users/iflem/OneDrive/Documents/wwc_app_data.qs2",
    "/home/antigravity/wwc_app_data.qs2"
  ))
  for (cand in qs2_candidates) {
    if (nzchar(cand) && file.exists(cand)) {
      qs2_path <- normalizePath(cand, winslash = "/", mustWork = TRUE)
      break
    }
  }

  if (refresh_models) {
    src_candidates <- unique(c(
      if (nzchar(source_arg)) source_arg else NULL,
      if (nzchar(qs2_path)) file.path(dirname(qs2_path), "womens_international_rankings.R") else NULL,
      "C:/Users/iflem/Documents/Work/WWC_App/womens_international_rankings.R",
      "C:/Users/iflem/Documents/Work/wwc_app/womens_international_rankings.R",
      "/home/antigravity/womens_international_rankings.R"
    ))
    src_file <- ""
    for (sc in src_candidates) {
      if (nzchar(sc) && file.exists(sc)) {
        src_file <- normalizePath(sc, winslash = "/", mustWork = TRUE)
        break
      }
    }
    if (!nzchar(src_file)) {
      stop("--refresh-models requested, but womens_international_rankings.R was not found. Pass --source=<path>.")
    }
    cat(sprintf("[WWC Exporter] Refreshing models from %s...\n", src_file))
    model_env <- new.env(parent = globalenv())
    sys.source(src_file, envir = model_env)
    wwc_payload <- list(
      df_master_probs    = model_env$run_global_monte_carlo(iterations = 10000),
      df_champs          = model_env$run_tournament_monte_carlo(iterations = 10000),
      lookups            = list(),
      df_rankings_wwr    = model_env$df_rankings_wwr,
      df_rankings_adv    = model_env$df_rankings_adv,
      wwr_full_env       = model_env$wwr_full_env,
      wwr_logit_model    = model_env$wwr_logit_model,
      fit_poisson_full   = model_env$fit_poisson_full,
      shared_levels_full = model_env$shared_levels_full,
      uefa_rankings      = model_env$uefa_rankings
    )
    target_qs2 <- if (nzchar(qs2_path)) qs2_path else file.path(quarto_dir, "data", "wwc_app_data.qs2")
    qs2::qs_save(wwc_payload, target_qs2)
    qs2_path <- target_qs2
    cat(sprintf("[WWC Exporter] Updated %s\n", qs2_path))
  } else {
    if (!nzchar(qs2_path)) {
      stop(paste0(
        "Unable to locate wwc_app_data.qs2.\n",
        "Pass --refit-live, --qs2=C:/path/to/wwc_app_data.qs2, or set WOSO_WWC_QS2 env var.\n",
        "Searched:\n  - ", paste(qs2_candidates, collapse = "\n  - ")
      ))
    }
    cat(sprintf("[WWC Exporter] Reading payload: %s\n", qs2_path))
    wwc_payload <- qs2::qs_read(qs2_path)
  }
}

# --- 5. EXTRACT & VERIFY EXACT POISSON GLM AND ORDERED LOGIT (POLR) PARAMETERS ---
fit_poisson <- wwc_payload$fit_poisson_full
shared_levels <- as.character(wwc_payload$shared_levels_full)
wwr_logit <- wwc_payload$wwr_logit_model
wwr_env <- wwc_payload$wwr_full_env

if (is.null(fit_poisson) || length(shared_levels) == 0 || is.null(wwr_logit)) {
  stop("Model payload is missing fit_poisson_full, shared_levels_full, or wwr_logit_model.")
}

p_coefs <- stats::coef(fit_poisson)
ref_team <- shared_levels[1]
poisson_intercept <- unname(as.numeric(p_coefs[["(Intercept)"]]))
poisson_home_adv <- unname(as.numeric(p_coefs[["home_adv"]]))
if (is.na(poisson_intercept) || is.na(poisson_home_adv)) {
  stop("Failed extracting (Intercept) or home_adv from fit_poisson_full.")
}

poisson_teams <- list()
for (t in shared_levels) {
  a_val <- if (t == ref_team) 0 else unname(as.numeric(p_coefs[paste0("team", t)]))
  d_val <- if (t == ref_team) 0 else unname(as.numeric(p_coefs[paste0("opponent", t)]))
  if (is.na(a_val)) a_val <- 0
  if (is.na(d_val)) d_val <- 0
  poisson_teams[[t]] <- list(a = round(a_val, 8), d = round(d_val, 8))
}

probe_pool <- intersect(
  c(ref_team, "United States", "Brazil", "England", "Spain", "Germany", "Japan", "France", "Sweden", "Norway", "Morocco", "Canada"),
  shared_levels
)
if (length(probe_pool) < 4) probe_pool <- head(shared_levels, 6)

max_lam_exact_err <- 0
max_lam_ser_err <- 0
for (t1 in probe_pool) {
  for (t2 in probe_pool) {
    if (t1 == t2) next
    for (h in c(0, 1)) {
      pred_r <- as.numeric(suppressWarnings(stats::predict(
        fit_poisson,
        newdata = data.frame(
          team = factor(t1, levels = shared_levels),
          opponent = factor(t2, levels = shared_levels),
          home_adv = h
        ),
        type = "response"
      )))
      a_raw <- if (t1 == ref_team) 0 else unname(as.numeric(p_coefs[paste0("team", t1)]))
      d_raw <- if (t2 == ref_team) 0 else unname(as.numeric(p_coefs[paste0("opponent", t2)]))
      if (is.na(a_raw)) a_raw <- 0
      if (is.na(d_raw)) d_raw <- 0
      lam_exact <- exp(poisson_intercept + a_raw + d_raw + h * poisson_home_adv)
      lam_ser <- exp(poisson_intercept + poisson_teams[[t1]]$a + poisson_teams[[t2]]$d + h * poisson_home_adv)
      max_lam_exact_err <- max(max_lam_exact_err, abs(lam_exact - pred_r))
      max_lam_ser_err <- max(max_lam_ser_err, abs(lam_ser - pred_r))
    }
  }
}
stopifnot(max_lam_exact_err < 1e-12, max_lam_ser_err < 1e-6)
cat(sprintf("[WWC Exporter] * Poisson GLM parity verified across %d pairs (exact=%.3e, serialized=%.3e)\n",
            length(probe_pool) * (length(probe_pool) - 1L) * 2L, max_lam_exact_err, max_lam_ser_err))

polr_beta <- unname(as.numeric(wwr_logit$coefficients[["rating_diff_adj"]]))
polr_zeta <- wwr_logit$zeta
zeta_away_draw <- unname(as.numeric(polr_zeta[["AwayWin|Draw"]]))
zeta_draw_home <- unname(as.numeric(polr_zeta[["Draw|HomeWin"]]))
stopifnot(!is.na(polr_beta), !is.na(zeta_away_draw), !is.na(zeta_draw_home))

max_polr_err <- 0
test_diffs <- c(-800, -450, -200, -100, -25, 0, 25, 100, 200, 450, 800)
r_polr_mat <- stats::predict(wwr_logit, newdata = data.frame(rating_diff_adj = test_diffs), type = "probs")
for (i in seq_along(test_diffs)) {
  eta <- polr_beta * test_diffs[i]
  p_away <- stats::plogis(zeta_away_draw - eta)
  p_draw <- stats::plogis(zeta_draw_home - eta) - p_away
  p_home <- 1 - stats::plogis(zeta_draw_home - eta)
  e_i <- max(
    abs(p_away - unname(r_polr_mat[i, "AwayWin"])),
    abs(p_draw - unname(r_polr_mat[i, "Draw"])),
    abs(p_home - unname(r_polr_mat[i, "HomeWin"]))
  )
  max_polr_err <- max(max_polr_err, e_i)
}
stopifnot(max_polr_err < 1e-12)
cat(sprintf("[WWC Exporter] * WWR Ordered Logit (polr) parity verified (max_err=%.3e)\n", max_polr_err))

# --- 6. RANKINGS, RATINGS, UEFA SEEDINGS & PRECOMPUTED ODDS ---
df_wwr <- wwc_payload$df_rankings_wwr %>%
  dplyr::transmute(
    rank = as.integer(Rank),
    team = as.character(Team),
    rating = round(as.numeric(WWR_Rating), 3)
  ) %>%
  dplyr::arrange(rank)

df_adv <- wwc_payload$df_rankings_adv %>%
  dplyr::transmute(
    rank = as.integer(Rank),
    team = as.character(Team),
    net_strength = round(as.numeric(Net_Strength), 5),
    attack = round(as.numeric(Attack), 5),
    defense = round(-as.numeric(Defense_Weakness), 5)
  ) %>%
  dplyr::arrange(rank)

wwr_ratings <- list()
if (is.environment(wwr_env)) {
  env_list <- as.list(wwr_env)
  for (nm in names(env_list)) {
    v <- suppressWarnings(as.numeric(env_list[[nm]]))
    if (!is.na(v)) wwr_ratings[[nm]] <- round(v, 3)
  }
}
for (i in seq_len(nrow(df_wwr))) {
  if (is.null(wwr_ratings[[df_wwr$team[i]]])) {
    wwr_ratings[[df_wwr$team[i]]] <- df_wwr$rating[i]
  }
}

uefa_vec <- wwc_payload$uefa_rankings %||% config$uefa_rankings %||% default_uefa_rankings
uefa_rank_list <- list()
for (nm in names(uefa_vec)) {
  uefa_rank_list[[nm]] <- as.integer(uefa_vec[[nm]])
}

parse_prob_col <- function(x) {
  if (is.numeric(x)) return(as.numeric(x))
  as.numeric(sub("%$", "", as.character(x))) / 100
}

precomputed_playoff_odds <- list()
precomputed_qual_odds <- list()
precomputed_champ_odds <- list()
if (!is.null(wwc_payload$df_master_probs) && nrow(wwc_payload$df_master_probs) > 0) {
  df_mp <- wwc_payload$df_master_probs %>%
    dplyr::transmute(
      team = as.character(Team),
      prob = round(parse_prob_col(Probability), 5)
    ) %>%
    dplyr::arrange(dplyr::desc(prob))
  prob_sum <- sum(df_mp$prob, na.rm = TRUE)
  if (prob_sum > 10) {
    precomputed_qual_odds <- lapply(seq_len(nrow(df_mp)), function(i) list(team = df_mp$team[i], prob = df_mp$prob[i]))
  } else {
    precomputed_playoff_odds <- lapply(seq_len(nrow(df_mp)), function(i) list(team = df_mp$team[i], prob = df_mp$prob[i]))
  }
}
if (!is.null(wwc_payload$df_champs) && nrow(wwc_payload$df_champs) > 0) {
  df_ch <- wwc_payload$df_champs %>%
    dplyr::transmute(
      team = as.character(Team),
      win_prob = round(parse_prob_col(Win_Prob), 6)
    ) %>%
    dplyr::arrange(dplyr::desc(win_prob))
  precomputed_champ_odds <- lapply(seq_len(nrow(df_ch)), function(i) list(team = df_ch$team[i], win_prob = df_ch$win_prob[i]))
}
if (refit_live && !is.null(existing_payload$precomputed_odds)) {
  if (length(precomputed_playoff_odds) == 0L) precomputed_playoff_odds <- existing_payload$precomputed_odds$playoff_3slots %||% list()
  if (length(precomputed_qual_odds) == 0L) precomputed_qual_odds <- existing_payload$precomputed_odds$qual_32slots %||% list()
  if (length(precomputed_champ_odds) == 0L) precomputed_champ_odds <- existing_payload$precomputed_odds$champions %||% list()
}

# Reconcile aliases cleanly against actual shared_levels in this payload
aliases <- if (!is.null(config$aliases)) config$aliases else list()
if (is.null(aliases[["Türkiye"]])) aliases[["Türkiye"]] <- "Turkey"
if (is.null(aliases[["Chinese Taipei"]])) aliases[["Chinese Taipei"]] <- "Taiwan"
if (is.null(aliases[["DPR Korea"]])) aliases[["DPR Korea"]] <- "North Korea"

resolved_aliases <- list()
for (k in names(aliases)) {
  target <- as.character(aliases[[k]])
  if (target %in% shared_levels) {
    resolved_aliases[[k]] <- target
  } else if (k %in% shared_levels) {
    resolved_aliases[[target]] <- k
  } else {
    resolved_aliases[[k]] <- target
  }
}

# Assert that every active tournament team in config resolves in both Poisson GLM and WWR
collect_slot_teams <- function(items) {
  if (is.null(items)) return(character())
  unlist(lapply(items, function(x) {
    if (is.list(x) && !is.null(names(x))) c(x$t1, x$t2) else unlist(x)
  }), use.names = FALSE)
}
active_cfg_teams <- unique(c(
  unlist(config$direct_qualifiers, use.names = FALSE),
  unlist(config$caf$direct, use.names = FALSE),
  unlist(config$caf$playoff, use.names = FALSE),
  collect_slot_teams(config$uefa$r1_path1),
  collect_slot_teams(config$uefa$r1_path2),
  collect_slot_teams(config$concacaf$qf),
  unlist(config$inter_confed$afc, use.names = FALSE),
  unlist(config$inter_confed$conmebol, use.names = FALSE),
  as.character(config$inter_confed$ofc %||% character())
))
active_cfg_teams <- active_cfg_teams[!is.na(active_cfg_teams) & nzchar(active_cfg_teams)]

resolves_in <- function(team, key_set) {
  if (team %in% key_set) return(TRUE)
  a1 <- resolved_aliases[[team]]
  if (!is.null(a1) && a1 %in% key_set) return(TRUE)
  rev_hits <- names(resolved_aliases)[vapply(resolved_aliases, identical, logical(1), team)]
  any(rev_hits %in% key_set)
}
missing_glm <- active_cfg_teams[!vapply(active_cfg_teams, resolves_in, logical(1), shared_levels)]
missing_wwr <- active_cfg_teams[!vapply(active_cfg_teams, resolves_in, logical(1), names(wwr_ratings))]
if (length(missing_glm) > 0L) {
  stop(sprintf("Active config teams missing from Poisson GLM: %s", paste(missing_glm, collapse = ", ")))
}
if (length(missing_wwr) > 0L) {
  stop(sprintf("Active config teams missing from WWR ratings: %s", paste(missing_wwr, collapse = ", ")))
}

# --- 7. BUILD & WRITE UNIFIED WEB PAYLOAD (ATOMIC) ---
web_payload <- list(
  meta = list(
    generated_utc = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
    source_mode = source_mode,
    source_qs2 = basename(qs2_path),
    model_data_max_date = model_data_max_date,
    n_intl_matches = n_intl_matches,
    n_fifa_supplement_matches = n_fifa_supplement_matches,
    corpus_fingerprint = corpus_fingerprint,
    last_results_sync_utc = config$last_results_sync_utc %||% NULL,
    results_source = config$results_source %||% NULL,
    n_model_teams = length(shared_levels),
    n_wwr_teams = nrow(df_wwr),
    n_adv_teams = nrow(df_adv)
  ),
  models = list(
    poisson = list(
      intercept = round(poisson_intercept, 8),
      home_adv = round(poisson_home_adv, 8),
      fallback_lambda = as.numeric(config$fallback_lambda %||% 1.25),
      teams = poisson_teams
    ),
    wwr_polr = list(
      beta = round(polr_beta, 10),
      zeta_away_draw = round(zeta_away_draw, 10),
      zeta_draw_home = round(zeta_draw_home, 10),
      home_bonus = 100,
      fallback_rating = as.numeric(config$fallback_wwr %||% 1300),
      ratings = wwr_ratings
    )
  ),
  aliases = resolved_aliases,
  rankings = list(
    wwr = lapply(seq_len(nrow(df_wwr)), function(i) {
      list(rank = df_wwr$rank[i], team = df_wwr$team[i], rating = df_wwr$rating[i])
    }),
    net_strength = lapply(seq_len(nrow(df_adv)), function(i) {
      list(
        rank = df_adv$rank[i],
        team = df_adv$team[i],
        net_strength = df_adv$net_strength[i],
        attack = df_adv$attack[i],
        defense = df_adv$defense[i]
      )
    })
  ),
  uefa_rankings = uefa_rank_list,
  precomputed_odds = list(
    playoff_3slots = precomputed_playoff_odds,
    qual_32slots = precomputed_qual_odds,
    champions = precomputed_champ_odds,
    conditioned_table = existing_payload$precomputed_odds$conditioned_table %||% NULL
  ),
  config = config
)

json_txt <- jsonlite::toJSON(web_payload, auto_unbox = TRUE, null = "null", digits = 8)
tmp_json_path <- paste0(out_json_path, ".", Sys.getpid(), ".tmp")
writeLines(json_txt, tmp_json_path, useBytes = TRUE)
# Validate round-trip before promoting
invisible(jsonlite::fromJSON(tmp_json_path, simplifyVector = FALSE))
invisible(file.rename(tmp_json_path, out_json_path))

fsize_kb <- file.info(out_json_path)$size / 1024
cat(sprintf("[WWC Exporter] Wrote %s (%.1f KB, %d Poisson teams, %d WWR teams, mode=%s)\n",
            out_json_path, fsize_kb, length(shared_levels), nrow(df_wwr), source_mode))
