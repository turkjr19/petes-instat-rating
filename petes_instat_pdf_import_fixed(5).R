
# ============================================================
# PETERBOROUGH PETES
# INSTAT PLAYER GAME STATISTICS EXTRACTION
#
# 1. Reads every PDF in the PDF folder
# 2. Identifies game information from page 1
# 3. Selects page 3 (home) or page 11 (away)
# 4. Extracts Petes player statistics
# 5. Excludes goalies listed in goalie_names
# 6. Combines all games into one master dataset
#
# Output:
# Data/petes_player_game_stats.csv
# Data/petes_game_log.csv
# ============================================================


# 1. PACKAGES ------------------------------------------------

library(tidyverse)
library(pdftools)
library(lubridate)


# 2. PROJECT FOLDERS -----------------------------------------

setwd("~/Documents/hockey/instat/Petes_Index_Rating")

pdf_folder <- "PDF"
data_folder <- "Data"

dir.create(data_folder, showWarnings = FALSE, recursive = TRUE)

# Add Petes goalie names here when we establish the roster.
# Names should match the surnames printed in the reports.

goalie_names <- character(0)


# 3. HELPER FUNCTIONS ----------------------------------------

# Extract text from a specific horizontal range in a PDF row.

get_cell <- function(row, xmin, xmax) {
  
  row |>
    filter(x >= xmin, x < xmax) |>
    arrange(x) |>
    pull(text) |>
    paste(collapse = " ") |>
    str_squish()
  
}


# Group PDF words into visual rows.
# PDF text coordinates can differ slightly within the same printed line,
# so grouping by round(y, 1) can split one player across multiple rows.

add_pdf_row_id <- function(pdf_words, tolerance = 2.5) {

  pdf_words |>
    arrange(y, x) |>
    mutate(
      y_row = cumsum(c(TRUE, diff(y) > tolerance))
    )

}


# Convert missing-value symbols to NA.

clean_value <- function(x) {
  
  x <- str_trim(x)
  
  if (is.na(x) || x == "" || x == "—" || x == "-") {
    return(NA_character_)
  }
  
  x
  
}


# Extract a numeric value.

get_number <- function(x) {
  
  x <- clean_value(x)
  
  if (is.na(x)) return(NA_real_)
  
  suppressWarnings(
    as.numeric(str_extract(x, "-?\\d+\\.?\\d*"))
  )
  
}


# Extract a percentage.

get_percentage <- function(x) {
  
  x <- clean_value(x)
  
  if (is.na(x)) return(NA_real_)
  
  suppressWarnings(
    as.numeric(str_extract(x, "\\d+\\.?\\d*"))
  )
  
}


# Extract two numbers separated by a slash.

get_pair <- function(x, position = 1) {
  
  x <- clean_value(x)
  
  if (is.na(x)) return(NA_real_)
  
  values <- str_extract_all(x, "\\d+")[[1]]
  
  if (length(values) < position) return(NA_real_)
  
  as.numeric(values[position])
  
}


# Convert MM:SS to minutes.

toi_minutes <- function(x) {
  
  x <- clean_value(x)
  
  if (is.na(x)) return(NA_real_)
  
  parts <- str_split(x, ":", simplify = TRUE)
  
  if (ncol(parts) != 2) return(NA_real_)
  
  as.numeric(parts[1]) + as.numeric(parts[2]) / 60
  
}


# 4. READ GAME INFORMATION FROM PAGE 1 ------------------------

get_game_info <- function(pdf_file) {
  
  page1 <- pdf_text(pdf_file)[1]
  
  lines <- str_split(page1, "\n")[[1]] |>
    str_squish()
  
  game_line <- lines[
    str_detect(lines, "\\d+\\s*:\\s*\\d+")
  ][1]
  
  date_line <- lines[
    str_detect(lines, "^\\d{2}\\.\\d{2}\\.\\d{4}")
  ][1]
  
  if (is.na(game_line) || is.na(date_line)) {
    stop("Could not identify game information: ",
         basename(pdf_file))
  }
  
  game_match <- str_match(
    game_line,
    "^(.*?)\\s+(\\d+)\\s*:\\s*(\\d+)\\s+(.*?)$"
  )
  
  if (any(is.na(game_match))) {
    stop("Could not identify teams and score: ",
         basename(pdf_file))
  }
  
  home_team <- str_trim(game_match[2])
  away_team <- str_trim(game_match[5])
  
  home_score <- as.numeric(game_match[3])
  away_score <- as.numeric(game_match[4])
  
  # The date printed in the InStat PDF is one day later than the actual game date.
  # Adjust it here so every downstream CSV and dashboard uses the correct date.
  game_date <- dmy(
    str_extract(date_line, "\\d{2}\\.\\d{2}\\.\\d{4}")
  ) - days(1)
  
  if (str_detect(
    home_team,
    regex("PETERBOROUGH PETES", ignore_case = TRUE)
  )) {
    
    home_away <- "Home"
    stats_page <- 3
    opponent <- away_team
    
    petes_score <- home_score
    opponent_score <- away_score
    
  } else if (str_detect(
    away_team,
    regex("PETERBOROUGH PETES", ignore_case = TRUE)
  )) {
    
    home_away <- "Away"
    stats_page <- 11
    opponent <- home_team
    
    petes_score <- away_score
    opponent_score <- home_score
    
  } else {
    
    stop("Peterborough Petes not found in: ",
         basename(pdf_file))
    
  }
  
  tibble(
    game_date = game_date,
    opponent = opponent,
    home_away = home_away,
    petes_score = petes_score,
    opponent_score = opponent_score,
    stats_page = stats_page
  )
  
}


# 5. EXTRACT MAIN PLAYER STATISTICS ---------------------------

extract_main_stats <- function(pdf_file, stats_page, game_info) {
  
  pdf_words <- pdf_data(pdf_file)[[stats_page]]
  
  # Group words into visual rows using a small coordinate tolerance.
  pdf_words <- add_pdf_row_id(pdf_words)
  
  rows <- pdf_words |>
    group_by(y_row) |>
    group_split()
  
  player_data <- map_dfr(rows, function(r) {
    
    jersey <- r |>
      filter(x >= 25, x < 42, str_detect(text, "^\\d+$"))
    
    player <- r |>
      filter(x >= 42, x < 90) |>
      arrange(x)
    
    # Main statistics table begins with jersey and player name.
    
    if (nrow(jersey) == 0 || nrow(player) == 0) {
      return(tibble())
    }
    
    instat <- get_cell(r, 90, 120)
    
    # Main table InStat rating must be numeric.
    
    if (!str_detect(instat, "^\\d+$")) {
      return(tibble())
    }
    
    shots_raw <- get_cell(r, 414, 442)
    faceoffs_raw <- get_cell(r, 647, 680)
    
    tibble(
      
      player_number = as.numeric(jersey$text[1]),
      
      player = paste(player$text, collapse = " "),
      
      instat_index = get_number(instat),
      
      goals = get_number(get_cell(r, 120, 149)),
      
      assists = get_number(get_cell(r, 149, 177)),
      
      points = get_number(get_cell(r, 177, 205)),
      
      plus_minus = get_number(get_cell(r, 205, 235)),
      
      time_on_ice = get_cell(r, 235, 270),
      
      toi_minutes = toi_minutes(get_cell(r, 235, 270)),
      
      shifts = get_number(get_cell(r, 270, 300)),
      
      power_play_time = get_cell(r, 300, 338),
      
      short_handed_time = get_cell(r, 338, 375),
      
      penalty_time = get_cell(r, 375, 414),
      
      shots = get_pair(shots_raw, 1),
      
      shots_on_goal = get_pair(shots_raw, 2),
      
      shooting_pct = get_percentage(get_cell(r, 442, 468)),
      
      power_play_shots = get_cell(r, 468, 498),
      
      corsi_plus = get_number(get_cell(r, 498, 528)),
      
      corsi_minus = get_number(get_cell(r, 528, 558)),
      
      corsi = get_number(get_cell(r, 558, 588)),
      
      hits = get_number(get_cell(r, 588, 618)),
      
      hits_against = get_number(get_cell(r, 618, 647)),
      
      faceoffs = get_pair(faceoffs_raw, 1),
      
      faceoffs_won = get_pair(faceoffs_raw, 2),
      
      faceoff_pct = get_percentage(get_cell(r, 680, 700)),
      
      faceoffs_dz = get_cell(r, 700, 730),
      
      faceoffs_oz = get_cell(r, 730, 760),
      
      shots_blocked = get_number(get_cell(r, 760, 800))
      
    )
    
  })
  
  if (nrow(player_data) == 0) {
    stop("No Petes player statistics found on page ",
         stats_page, ": ", basename(pdf_file))
  }
  
  player_data |>
    mutate(
      across(
        c(goals, assists, points, shots, shots_on_goal,
          corsi_plus, corsi_minus, corsi, hits,
          hits_against, faceoffs, faceoffs_won,
          shots_blocked),
        ~ replace_na(.x, 0)
      )
    )
  
}


# 6. EXTRACT CHALLENGES, TURNOVERS AND ENTRIES -------------

extract_additional_stats <- function(pdf_file, stats_page) {
  
  pdf_words <- pdf_data(pdf_file)[[stats_page]] |>
    add_pdf_row_id()
  
  rows <- pdf_words |>
    group_by(y_row) |>
    group_split()
  
  map_dfr(rows, function(r) {
    
    jersey <- r |>
      filter(x >= 25, x < 42, str_detect(text, "^\\d+$"))
    
    player <- r |>
      filter(x >= 42, x < 90) |>
      arrange(x)
    
    if (nrow(jersey) == 0 || nrow(player) == 0) {
      return(tibble())
    }
    
    # Additional tables are below the main statistics table.
    # Their rows contain the same player at three x positions.
    
    second_jersey <- r |>
      filter(x >= 290, x < 309, str_detect(text, "^\\d+$"))
    
    third_jersey <- r |>
      filter(x >= 560, x < 575, str_detect(text, "^\\d+$"))
    
    if (nrow(second_jersey) == 0 ||
        nrow(third_jersey) == 0) {
      return(tibble())
    }
    
    tibble(
      
      player_number = as.numeric(jersey$text[1]),
      
      player = paste(player$text, collapse = " "),
      
      # CHALLENGES
      
      puck_battles = get_pair(get_cell(r, 90, 116), 1),
      
      puck_battles_won = get_pair(get_cell(r, 90, 116), 2),
      
      puck_battles_pct = get_percentage(get_cell(r, 116, 145)),
      
      attacking_zone_battles = get_cell(r, 145, 166),
      
      attacking_zone_battles_pct =
        get_percentage(get_cell(r, 166, 195)),
      
      defensive_zone_battles = get_cell(r, 195, 220),
      
      defensive_zone_battles_pct =
        get_percentage(get_cell(r, 220, 260)),
      
      # TURNOVERS AND TAKEAWAYS
      
      puck_losses = get_number(get_cell(r, 360, 389)),
      
      puck_losses_defensive_zone =
        get_number(get_cell(r, 389, 417)),
      
      puck_recoveries = get_number(get_cell(r, 417, 447)),
      
      puck_recoveries_attacking_zone =
        get_number(get_cell(r, 447, 480)),
      
      # ENTRIES
      
      entries = get_number(get_cell(r, 625, 655)),
      
      entries_via_pass = get_number(get_cell(r, 655, 685)),
      
      entries_via_pass_pct =
        get_percentage(get_cell(r, 685, 705)),
      
      entries_via_stickhandling =
        get_number(get_cell(r, 705, 735)),
      
      entries_via_stickhandling_pct =
        get_percentage(get_cell(r, 735, 755)),
      
      entries_via_dump_in =
        get_number(get_cell(r, 755, 785)),
      
      entries_via_dump_in_pct =
        get_percentage(get_cell(r, 785, 820))
      
    )
    
  })
  
}


# 7. PROCESS ONE GAME ----------------------------------------

process_game <- function(pdf_file) {
  
  cat("\nProcessing:", basename(pdf_file), "\n")
  
  game_info <- get_game_info(pdf_file)
  
  cat("Date:", as.character(game_info$game_date), "\n")
  cat("Opponent:", game_info$opponent, "\n")
  cat("Home/Away:", game_info$home_away, "\n")
  cat("Using page:", game_info$stats_page, "\n")
  
  # Confirm the selected page is the Petes player page.
  
  selected_page <- pdf_text(pdf_file)[game_info$stats_page]
  
  if (!str_detect(
    selected_page,
    regex("PLAYERS' STATS: PETERBOROUGH PETES",
          ignore_case = TRUE)
  )) {
    
    stop("Selected page does not contain Petes player statistics: ",
         basename(pdf_file))
    
  }
  
  main_stats <- extract_main_stats(
    pdf_file,
    game_info$stats_page,
    game_info
  )
  
  additional_stats <- extract_additional_stats(
    pdf_file,
    game_info$stats_page
  )
  
  # Join the four statistical sections.
  
  game_data <- main_stats |>
    left_join(
      additional_stats,
      by = c("player_number", "player")
    )
  
  # Exclude goalies using the editable goalie list.
  
  game_data <- game_data |>
    filter(
      !str_to_lower(player) %in%
        str_to_lower(goalie_names)
    )
  
  # Attach game information to every player.
  
  game_data <- game_data |>
    mutate(
      game_date = game_info$game_date,
      opponent = game_info$opponent,
      home_away = game_info$home_away,
      petes_score = game_info$petes_score,
      opponent_score = game_info$opponent_score,
      result = case_when(
        petes_score > opponent_score ~ "W",
        petes_score < opponent_score ~ "L",
        TRUE ~ "T"
      ),
      source_pdf = basename(pdf_file)
    ) |>
    relocate(
      game_date, opponent, home_away,
      petes_score, opponent_score, result,
      player_number, player
    )
  
  cat("Petes players extracted:", nrow(game_data), "\n")
  cat("Players:", paste(game_data$player, collapse = ", "), "\n")
  
  game_data
  
}


# 8. FIND ALL PDF REPORTS ------------------------------------

pdf_files <- list.files(
  pdf_folder,
  pattern = "\\.pdf$",
  full.names = TRUE,
  ignore.case = TRUE
)

if (length(pdf_files) == 0) {
  stop("No PDF reports found in the PDF folder.")
}

cat("\nPDF reports found:", length(pdf_files), "\n")


# 9. PROCESS ALL REPORTS -------------------------------------

all_games <- map_dfr(
  pdf_files,
  function(f) {
    
    tryCatch(
      
      process_game(f),
      
      error = function(e) {
        
        cat("\nERROR:", basename(f), "\n")
        cat(conditionMessage(e), "\n")
        
        NULL
        
      }
      
    )
    
  }
)


# 10. CHECK FOR DUPLICATE PLAYER-GAME RECORDS ----------------

if (nrow(all_games) == 0) {
  stop("No player data was successfully extracted.")
}

duplicate_check <- all_games |>
  count(game_date, opponent, player) |>
  filter(n > 1)

if (nrow(duplicate_check) > 0) {
  
  warning("Duplicate player-game records detected.")
  
  print(duplicate_check)
  
}



# ============================================================
# 11. CLEAN AND FORMAT MASTER DATASET
# ============================================================

# Convert MM:SS into decimal minutes

clock_to_minutes <- function(x) {
  
  map_dbl(as.character(x), function(value) {
    
    if (is.na(value) || value %in% c("", "—", "-")) {
      return(0)
    }
    
    parts <- str_split(value, ":", simplify = TRUE)
    
    if (ncol(parts) != 2) {
      return(0)
    }
    
    as.numeric(parts[1]) + as.numeric(parts[2]) / 60
    
  })
  
}


all_games <- all_games |>
  
  # Convert TOI columns to decimal minutes
  mutate(
    
    toi_minutes = round(toi_minutes, 2),
    
    pp_toi = round(clock_to_minutes(power_play_time), 2),
    
    sh_toi = round(clock_to_minutes(short_handed_time), 2),
    
    pims = round(clock_to_minutes(penalty_time), 2),
    
    ev_toi = round(
      toi_minutes - pp_toi - sh_toi,
      2
    )
    
  ) |>
  
  # Replace missing puck battle counts with zero
  mutate(
    puck_battles = replace_na(puck_battles, 0),
    puck_battles_won = replace_na(puck_battles_won, 0)
  ) |>
  
  # Rename Corsi
  rename(
    `corsi_for%` = corsi
  ) |>
  
  # Correct the player name in the four reports where Dennis was
  # incorrectly identified as Cooper.
  mutate(
    player = if_else(player == "Cooper", "Dennis", player)
  ) |>
  
  # Keep only required columns
  select(
    
    game_date,
    opponent,
    home_away,
    petes_score,
    opponent_score,
    result,
    
    
    player,
    
    instat_index,
    goals,
    assists,
    points,
    
    time_on_ice,
    toi_minutes,
    ev_toi,
    pp_toi,
    sh_toi,
    pims,
    shifts,
    
    shots,
    shots_on_goal,
    
    corsi_plus,
    corsi_minus,
    `corsi_for%`,
    
    hits,
    hits_against,
    shots_blocked,
    
    puck_battles,
    puck_battles_won,
    puck_battles_pct,
    
    source_pdf
    
  ) |>
  
  arrange(game_date, player)


# ============================================================
# 12. SAVE MASTER DATASET
# ============================================================

cat("\nPlayer-name correction applied: Cooper -> Dennis\n")
cat("Dennis records in final dataset:", sum(all_games$player == "Dennis", na.rm = TRUE), "\n")

write_csv(
  all_games,
  file.path(data_folder, "petes_player_game_stats.csv")
)

cat("\nSaved player-game statistics to:",
    file.path(data_folder, "petes_player_game_stats.csv"), "\n")


# ============================================================
# 13. CREATE AND SAVE GAME LOG
# ============================================================

# One row per PDF/game, with the game result and the number of
# Petes skaters successfully extracted from that report.
# source_pdf is included so that separate reports are not merged
# if two games happen to share the same date and opponent.

game_log <- all_games |>
  group_by(
    game_date,
    opponent,
    home_away,
    petes_score,
    opponent_score,
    result,
    source_pdf
  ) |>
  summarise(
    players_extracted = n_distinct(player),
    .groups = "drop"
  ) |>
  arrange(game_date, opponent)

write_csv(
  game_log,
  file.path(data_folder, "petes_game_log.csv")
)

cat("Saved game log to:",
    file.path(data_folder, "petes_game_log.csv"), "\n")


# Show the number of players extracted from each game.
print(game_log, n = Inf)
