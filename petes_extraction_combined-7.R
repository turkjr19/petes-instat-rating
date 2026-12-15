# ============================================================
# PETERBOROUGH PETES - INSTAT EXTRACTION
# PAGE 1:  GAME DATE, TEAMS AND SCORE
# PAGE 2:  PETERBOROUGH SKATER STATS ONLY
# PAGE 5:  ZONE ENTRIES (total, pass, stick, dump counts)
# PAGE 6:  TURNOVERS AND TAKEAWAYS
# PAGE 12: TOTAL PUCK BATTLES
#
# Puck battles: ONLY the first column under Total - All.
# Example: PDF shows 4/10 40.0%
#   puck_battles_won   = 4
#   puck_battles_total = 10
#   battle_perc        = 40
# The printed percentage is ignored.
# ============================================================


# ------------------------------------------------------------
# 1. PACKAGES
# ------------------------------------------------------------

suppressPackageStartupMessages({
  library(pdftools)
  library(dplyr)
  library(stringr)
  library(purrr)
  library(readr)
  library(tibble)
})


# ------------------------------------------------------------
# 2. FOLDERS
# ------------------------------------------------------------

project_folder <- path.expand("~/Documents/instat_rating")

pdf_folder <- file.path(project_folder, "PDF")
data_folder <- file.path(project_folder, "Data")

dir.create(data_folder, showWarnings = FALSE, recursive = TRUE)


# ------------------------------------------------------------
# 3. HELPER FUNCTIONS
# ------------------------------------------------------------

to_number <- function(x) {
  x <- str_trim(x)
  x[x %in% c("-", "—", "")] <- NA_character_
  suppressWarnings(as.numeric(x))
}

time_to_minutes <- function(x) {
  parts <- str_split_fixed(x, ":", 2)

  suppressWarnings(
    as.numeric(parts[, 1]) +
      as.numeric(parts[, 2]) / 60
  )
}


# ------------------------------------------------------------
# 4. PAGE 1 - GAME INFORMATION
# ------------------------------------------------------------

extract_game_info <- function(pdf_file) {

  page1 <- pdf_text(pdf_file)[1]

  # Extract score line, regardless of whether Peterborough
  # appears first (home) or second (away).

  score_line <- str_match(
    page1,
    "(?m)^\\s*(.+?)\\s+(\\d+)\\s*:\\s*(\\d+)\\s+(.+?)\\s*$"
  )

  if (any(is.na(score_line))) {
    stop("Could not identify score line in: ", basename(pdf_file))
  }

  team1 <- str_trim(score_line[2])
  score1 <- as.integer(score_line[3])
  score2 <- as.integer(score_line[4])
  team2 <- str_trim(score_line[5])

  # Identify Peterborough's position in the score line

  if (str_detect(team1, regex("Peterborough Petes", ignore_case = TRUE))) {

    home_away <- "Home"
    opponent <- team2
    petes_score <- score1
    opponent_score <- score2

  } else if (str_detect(team2, regex("Peterborough Petes", ignore_case = TRUE))) {

    home_away <- "Away"
    opponent <- team1
    petes_score <- score2
    opponent_score <- score1

  } else {
    stop("Peterborough Petes not found in score line: ", basename(pdf_file))
  }

  # Extract printed date

  date_match <- str_match(
    page1,
    "(\\d{1,2}\\s+[A-Za-z]{3}\\s+\\d{4})"
  )

  if (is.na(date_match[2])) {
    stop("Could not identify game date in: ", basename(pdf_file))
  }

  game_date <- as.Date(date_match[2], format = "%d %b %Y")

  tibble(
    game_date = game_date,
    opponent = opponent,
    home_away = home_away,
    petes_score = petes_score,
    opponent_score = opponent_score,
    result = case_when(
      petes_score > opponent_score ~ "W",
      petes_score < opponent_score ~ "L",
      TRUE ~ "T"
    )
  )
}


# ------------------------------------------------------------
# 5. PAGE 2 - PETERBOROUGH SKATER STATS
# ------------------------------------------------------------

extract_skater_stats <- function(pdf_file) {

  page2 <- pdf_text(pdf_file)[2]

  # Keep only the Peterborough skater section.
  # Stop before the goalie section.

  section_start <- str_locate(page2, "Peterborough Petes Skater Stats")[1]
  section_end <- str_locate(page2, "Peterborough Petes Goalie Stats")[1]

  if (is.na(section_start)) {
    stop("Could not find Petes skater section: ", basename(pdf_file))
  }

  if (is.na(section_end)) {
    stop("Could not find Petes goalie heading: ", basename(pdf_file))
  }

  skater_section <- str_sub(page2, section_start, section_end - 1)

  lines <- str_split(skater_section, "\n")[[1]]
  lines <- str_trim(lines)

  # Skater rows begin with a jersey number.
  player_lines <- lines[str_detect(lines, "^\\d+\\s+")]

  if (length(player_lines) == 0) {
    stop("No skater rows found: ", basename(pdf_file))
  }

  # Parse each row.
  # The PP SHOTS column can be blank in the PDF.
  # When one value is missing, insert NA in that column.

  skaters <- map_dfr(player_lines, function(line) {

    # Jersey, player name and position
    prefix <- str_match(
      line,
      "^\\s*(\\d+)\\s+(.+?)\\s{2,}([CD])\\s+"
    )

    if (any(is.na(prefix))) {
      return(NULL)
    }

    jersey <- as.integer(prefix[2])
    player <- str_trim(prefix[3])
    position <- prefix[4]

    remaining <- str_remove(
      line,
      "^\\s*\\d+\\s+.+?\\s{2,}[CD]\\s+"
    )

    values <- str_split(str_squish(remaining), "\\s+")[[1]]

    # Expected 22 statistical fields.
    # If PP SHOTS is blank, it may be absent from the text.
    if (length(values) == 21) {
      values <- append(values, NA_character_, after = 10)
    }

    if (length(values) != 22) {
      warning(
        "Unexpected number of statistics for jersey ",
        jersey,
        " - ",
        player,
        ". Found ",
        length(values),
        " values. Row skipped."
      )
      return(NULL)
    }

    tibble(
      jersey = jersey,
      player = player,
      position = position,

      goals = to_number(values[1]),
      assists = to_number(values[2]),
      points = to_number(values[3]),
      plus_minus = to_number(values[4]),

      toi = values[5],
      pp_toi = values[6],
      pk_toi = values[7],
      pim = values[8],

      sat = to_number(values[9]),
      sog = to_number(values[10]),
      pp_shots = to_number(values[11]),

      xg = to_number(values[12]),
      xgt = to_number(values[13]),
      xgopp = to_number(values[14]),
      nxg = to_number(values[15]),

      hits = to_number(values[16]),
      blocks = to_number(values[17]),

      corsi_for = to_number(values[18]),
      corsi_against = to_number(values[19]),
      corsi = to_number(values[20]),

      oz_pct = to_number(str_remove(values[21], "%")),
      dz_pct = to_number(str_remove(values[22], "%"))
    )
  })

  if (nrow(skaters) == 0) {
    stop("No valid skater rows extracted: ", basename(pdf_file))
  }

  skaters |>
    mutate(
      toi_minutes = time_to_minutes(toi),
      pp_toi_minutes = time_to_minutes(pp_toi),
      pk_toi_minutes = time_to_minutes(pk_toi)
    )
}


# ------------------------------------------------------------
# 6. PAGE 12 - PUCK BATTLES
# ------------------------------------------------------------

extract_puck_battles <- function(pdf_file) {

  page12 <- pdftools::pdf_data(pdf_file)[[12]]

  # Identify player rows

  player_rows <- page12 |>
    filter(
      x < 80,
      str_detect(text, "^#\\d+")
    ) |>
    distinct(y, .keep_all = TRUE)

  if (nrow(player_rows) == 0) {
    stop("Could not find puck battle player rows: ", basename(pdf_file))
  }

  # Extract the first Total - All column.
  # Only select a text element containing a fraction.
  # This avoids accidentally reading 4/10 + 40.0% as 4/1040.

  get_total_battles <- function(row_y) {

    fraction <- page12 |>
      filter(
        abs(y - row_y) < 4,
        x >= 80,
        x < 135,
        str_detect(text, "\\d+\\s*/\\s*\\d+")
      ) |>
      arrange(x)

    if (nrow(fraction) == 0) {
      return(tibble(
        puck_battles_won = NA_real_,
        puck_battles_total = NA_real_,
        battle_perc = NA_real_
      ))
    }

    counts <- str_match(fraction$text[1], "(\\d+)\\s*/\\s*(\\d+)")

    won <- as.numeric(counts[1, 2])
    total <- as.numeric(counts[1, 3])

    tibble(
      puck_battles_won = won,
      puck_battles_total = total,
      battle_perc = if (total > 0) won / total * 100 else NA_real_
    )
  }

  # Extract each player

  map_dfr(seq_len(nrow(player_rows)), function(i) {

    row_y <- player_rows$y[i]

    # Get player name and jersey.

    name_words <- page12 |>
      filter(
        abs(y - row_y) < 2,
        x < 80
      ) |>
      arrange(x) |>
      pull(text)

    first_word <- name_words[1]

    jersey <- as.integer(str_extract(first_word, "\\d+"))

    surname_parts <- c(
      str_remove(first_word, "^#\\d+"),
      name_words[-1]
    )

    surname_parts <- str_trim(surname_parts)

    surname <- paste(
      surname_parts[surname_parts != ""],
      collapse = " "
    )

    # Extract battle numbers.

    battles <- get_total_battles(row_y)

    tibble(
      jersey = jersey,
      surname = surname,
      puck_battles_won = battles$puck_battles_won,
      puck_battles_total = battles$puck_battles_total,
      battle_perc = battles$battle_perc
    )
  })
}


# ------------------------------------------------------------
# PAGE 5 - ZONE ENTRIES
# Total plus Via Pass, Via Stickhandling and Via Dump In counts
# from the Petes "Zone Entries" table (percentages ignored).
# A dash in the PDF means 0.
# ------------------------------------------------------------

extract_zone_entries <- function(pdf_file, team = "Peterborough") {

  page5 <- pdftools::pdf_data(pdf_file)[[5]]
  middle <- pdftools::pdf_pagesize(pdf_file)$width[5] / 2

  # The team's "Zone Entries" heading (the team name also
  # appears higher up the page, so require "Zone" beside it)
  zone_y <- page5$y[page5$text == "Zone"]

  heading <- page5 |>
    filter(text == team, y %in% zone_y)

  if (nrow(heading) != 1) {
    stop("Could not find the ", team, " entries table: ", basename(pdf_file))
  }

  half <- if (heading$x < middle) {
    page5 |> filter(x < middle)
  } else {
    page5 |> filter(x >= middle)
  }

  player_rows <- half |>
    filter(y > heading$y, str_detect(text, "^#\\d+"))

  column <- half |>
    filter(y > heading$y, y < min(player_rows$y), text == "Total")

  if (nrow(player_rows) == 0 || nrow(column) != 1) {
    stop("Page 5 layout not recognised: ", basename(pdf_file))
  }

  # Right edge of each column: Total, then Via Pass,
  # Via Stickhandling and Via Dump In. Each category cell holds
  # a count followed by a percent; only the count is kept.

  via <- half |>
    filter(text == "Via", y > heading$y, y < min(player_rows$y)) |>
    arrange(x)

  if (nrow(via) != 3) {
    stop("Page 5 entry type columns not recognised: ", basename(pdf_file))
  }

  header_words <- half |>
    filter(abs(y - via$y[1]) < 3, x >= via$x[1] - 1)

  category_edges <- map_dbl(1:3, function(i) {
    upper <- if (i < 3) via$x[i + 1] else Inf
    words <- header_words |> filter(x >= via$x[i], x < upper)
    max(words$x + words$width)
  })

  edges <- c(column$x + column$width, category_edges)
  stat_names <- c("zone_entries", "entries_pass", "entries_stick", "entries_dump")

  read_row <- function(row_y) {

    map_dbl(1:4, function(i) {

      lower <- if (i == 1) -Inf else edges[i - 1] + 2

      cell <- half |>
        filter(
          abs(y - row_y) < 4,
          x + width > lower,
          x + width <= edges[i] + 4,
          str_detect(text, "^(\\d+|-|–|—)$")
        )

      if (nrow(cell) != 1) {
        return(NA_real_)
      }

      if (str_detect(cell$text, "\\d")) as.numeric(cell$text) else 0
    })
  }

  players <- map_dfr(seq_len(nrow(player_rows)), function(i) {

    as_tibble(as.list(setNames(read_row(player_rows$y[i]), stat_names))) |>
      mutate(
        jersey = as.integer(str_extract(player_rows$text[i], "\\d+")),
        .before = 1
      )
  })

  # Each player's three types should add up to the Total,
  # and the player sums should match the Team Total row.

  total_y <- half |>
    filter(y > max(player_rows$y), text == "Team") |>
    pull(y)

  types_ok <- isTRUE(all(
    players$zone_entries ==
      players$entries_pass + players$entries_stick + players$entries_dump
  ))

  team_ok <- length(total_y) > 0 &&
    isTRUE(all(colSums(players[stat_names]) == read_row(total_y[1])))

  if (!types_ok || !team_ok) {
    warning(
      "Zone entries do not match the Team Total or entry types: ",
      basename(pdf_file),
      call. = FALSE
    )
  }

  players
}


# ------------------------------------------------------------
# PAGE 6 - TURNOVERS AND TAKEAWAYS
# The page has both teams side by side. The team heading is
# used to pick the Petes half. A dash in the PDF means 0.
# ------------------------------------------------------------

extract_turnovers <- function(pdf_file, team = "Peterborough") {

  page6 <- pdftools::pdf_data(pdf_file)[[6]]
  middle <- pdftools::pdf_pagesize(pdf_file)$width[6] / 2

  # Table heading (y > 55 skips the score line at the top)
  heading <- page6 |>
    filter(text == team, y > 55)

  if (nrow(heading) != 1) {
    stop("Could not find the ", team, " table on page 6: ", basename(pdf_file))
  }

  half <- if (heading$x < middle) {
    page6 |> filter(x < middle)
  } else {
    page6 |> filter(x >= middle)
  }

  player_rows <- half |>
    filter(y > heading$y, str_detect(text, "^#\\d+"))

  # Right edge of each column, in order:
  # turnovers (Total, OZ, DZ), takeaways (Total, OZ, DZ)
  columns <- half |>
    filter(
      y > heading$y,
      y < min(player_rows$y),
      text %in% c("Total", "OZ", "DZ")
    ) |>
    arrange(x)

  if (nrow(player_rows) == 0 || nrow(columns) != 6) {
    stop("Page 6 layout not recognised: ", basename(pdf_file))
  }

  right_edges <- columns$x + columns$width

  read_row <- function(row_y) {

    map_dbl(right_edges, function(edge) {

      cell <- half |>
        filter(
          abs(y - row_y) < 4,
          abs(x + width - edge) < 4,
          str_detect(text, "^(\\d+|-|–|—)$")
        )

      if (nrow(cell) != 1) {
        return(NA_real_)
      }

      if (str_detect(cell$text, "\\d")) as.numeric(cell$text) else 0
    })
  }

  stat_names <- c(
    "turnovers", "turnovers_oz", "turnovers_dz",
    "takeaways", "takeaways_oz", "takeaways_dz"
  )

  make_row <- function(row_y) {
    as_tibble(as.list(setNames(read_row(row_y), stat_names)))
  }

  players <- map_dfr(seq_len(nrow(player_rows)), function(i) {

    make_row(player_rows$y[i]) |>
      mutate(
        jersey = as.integer(str_extract(player_rows$text[i], "\\d+")),
        .before = 1
      )
  })

  # Check the player sums against the Team Total row

  total_y <- half |>
    filter(y > max(player_rows$y), text == "Team") |>
    pull(y)

  if (length(total_y) == 0 ||
      !isTRUE(all(colSums(players[stat_names]) == read_row(total_y[1])))) {
    warning(
      "Turnovers/takeaways do not match the Team Total: ",
      basename(pdf_file),
      call. = FALSE
    )
  }

  players
}


# ------------------------------------------------------------
# 7. PROCESS ALL PDF FILES
# ------------------------------------------------------------

pdf_files <- list.files(
  pdf_folder,
  pattern = "\\.pdf$",
  full.names = TRUE,
  ignore.case = TRUE
)

if (length(pdf_files) == 0) {
  stop("No PDF files found in: ", pdf_folder)
}

game_info_list <- list()
skater_list <- list()
puck_list <- list()
turnover_list <- list()
entry_list <- list()

for (pdf_file in pdf_files) {

  game <- extract_game_info(pdf_file)

  game_info_list[[basename(pdf_file)]] <- game

  skater_list[[basename(pdf_file)]] <- extract_skater_stats(pdf_file) |>
    mutate(
      game_date = game$game_date,
      opponent = game$opponent,
      home_away = game$home_away,
      petes_score = game$petes_score,
      opponent_score = game$opponent_score,
      result = game$result,
      .before = 1
    )

  puck_list[[basename(pdf_file)]] <- extract_puck_battles(pdf_file) |>
    mutate(
      game_date = game$game_date,
      opponent = game$opponent,
      home_away = game$home_away,
      .before = 1
    )

  entry_list[[basename(pdf_file)]] <- extract_zone_entries(pdf_file) |>
    mutate(
      game_date = game$game_date,
      opponent = game$opponent,
      .before = 1
    )

  turnover_list[[basename(pdf_file)]] <- extract_turnovers(pdf_file) |>
    mutate(
      game_date = game$game_date,
      opponent = game$opponent,
      .before = 1
    )
}


# ------------------------------------------------------------
# 8. COMBINE ALL GAMES
# ------------------------------------------------------------

game_info <- bind_rows(game_info_list)

puck_battles <- bind_rows(puck_list) |>
  select(
    game_date,
    opponent,
    home_away,
    jersey,
    surname,
    puck_battles_won,
    puck_battles_total,
    battle_perc
  ) |>
  arrange(game_date, surname)

# Add puck battles to skater stats.
# "many-to-one" stops the script if a jersey appears twice in
# one game, instead of duplicating skater rows.

skater_stats <- bind_rows(skater_list) |>
  left_join(
    puck_battles |>
      select(
        game_date,
        opponent,
        jersey,
        puck_battles_won,
        puck_battles_total,
        battle_perc
      ),
    by = c("game_date", "opponent", "jersey"),
    relationship = "many-to-one"
  ) |>
  left_join(
    bind_rows(entry_list),
    by = c("game_date", "opponent", "jersey"),
    relationship = "many-to-one"
  ) |>
  left_join(
    bind_rows(turnover_list),
    by = c("game_date", "opponent", "jersey"),
    relationship = "many-to-one"
  ) |>
  arrange(game_date, jersey)


# ------------------------------------------------------------
# 9. SAVE CSV FILES
# ------------------------------------------------------------

write_csv(
  game_info,
  file.path(data_folder, "petes_game_info_validation.csv")
)

write_csv(
  skater_stats,
  file.path(data_folder, "petes_skater_stats_validation.csv")
)

write_csv(
  puck_battles,
  file.path(data_folder, "petes_puck_battles.csv")
)


# ------------------------------------------------------------
# 10. CHECKS - only report if something is wrong
# ------------------------------------------------------------

keys <- c("game_date", "opponent", "jersey")

# Turns problem rows into a short list for the warning message

warn_rows <- function(rows, problem) {
  if (nrow(rows) > 0) {
    warning(
      problem, ": ",
      paste0(rows$game_date, " #", rows$jersey, collapse = ", "),
      call. = FALSE
    )
  }
}

warn_rows(
  skater_stats |> count(game_date, jersey) |> filter(n > 1),
  "Duplicate jersey numbers"
)

warn_rows(
  skater_stats |> filter(is.na(puck_battles_total)),
  "Skaters with no puck battle data"
)

warn_rows(
  puck_battles |> anti_join(skater_stats, by = keys),
  "Puck battle players not in skater stats"
)

warn_rows(
  skater_stats |> filter(is.na(turnovers) | is.na(takeaways)),
  "Skaters with no turnover/takeaway data"
)

warn_rows(
  skater_stats |> filter(is.na(zone_entries) | is.na(entries_pass) |
                           is.na(entries_stick) | is.na(entries_dump)),
  "Skaters with no zone entry data"
)

message("Extraction complete: ", length(pdf_files), " game(s) processed.")
