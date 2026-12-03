# Data loading ----
#
# Read every CSV once at startup, parse dates, tag each row with its season and
# check the obvious ways the files can drift out of step with each other.

# Who we are on the league site, and so which row of the league table is ours.
# It lives here rather than in R/scrape.R because the export reads it and never
# loads the scraper. Sourcing that would pull rvest and httr into a process that
# only ever reads CSVs.
OUR_TEAM <- "Borulanta"

# Column types ----
#
# Pinned rather than guessed, and shared with the sync so the two never disagree
# about a file: an all-digit fixture id guesses as a number and stops being a
# string, and an empty match_events.csv guesses every column as character,
# minute included.

MATCH_COLUMNS <- readr::cols(
  date = readr::col_character(),
  opponent = readr::col_character(),
  goals_for = readr::col_integer(),
  goals_against = readr::col_integer(),
  dl_match_id = readr::col_character()
)

EVENT_COLUMNS <- readr::cols(
  date = readr::col_character(),
  dl_match_id = readr::col_character(),
  team = readr::col_character(),
  minute = readr::col_integer(),
  event_type = readr::col_character(),
  player = readr::col_character()
)

# The two snapshot files the sync replaces wholesale each run. Neither is part
# of the permanent record, and neither exists on a fresh clone until the first
# sync. So both are read tolerantly and both come back empty rather than
# stopping the export.

FIXTURE_COLUMNS <- readr::cols(
  date = readr::col_character(),
  opponent = readr::col_character(),
  dl_match_id = readr::col_character(),
  kickoff = readr::col_character(),
  pitch = readr::col_character()
)

LEAGUE_TABLE_COLUMNS <- readr::cols(
  position = readr::col_integer(),
  team = readr::col_character(),
  played = readr::col_integer(),
  won = readr::col_integer(),
  drawn = readr::col_integer(),
  lost = readr::col_integer(),
  goals_for = readr::col_integer(),
  goals_against = readr::col_integer(),
  goal_difference = readr::col_integer(),
  points = readr::col_integer(),
  scraped_on = readr::col_character()
)

# Every league result the sync has seen, ours included, accumulated across
# seasons. History rather than a snapshot, but read tolerantly for the same
# reason as the two above: it does not exist until the first sync writes it.

LEAGUE_RESULT_COLUMNS <- readr::cols(
  date = readr::col_character(),
  home_team = readr::col_character(),
  away_team = readr::col_character(),
  home_goals = readr::col_integer(),
  away_goals = readr::col_integer(),
  dl_match_id = readr::col_character()
)

# The hand-edited files. Short, but pinned for the same reason: a guessed type
# is right until the day one cell makes it wrong.

PLAYER_COLUMNS <- readr::cols(
  player = readr::col_character(),
  guest = readr::col_logical()
)

ROSTER_COLUMNS <- readr::cols(
  season_id = readr::col_character(),
  player = readr::col_character(),
  core = readr::col_logical()
)

ATTENDANCE_COLUMNS <- readr::cols(
  date = readr::col_character(),
  player = readr::col_character()
)

PAYMENT_COLUMNS <- readr::cols(
  date = readr::col_character(),
  player = readr::col_character(),
  amount = readr::col_double()
)

NAME_MAP_COLUMNS <- readr::cols(
  site_name = readr::col_character(),
  player = readr::col_character()
)

UNCREDITED_GOAL_COLUMNS <- readr::cols(
  date = readr::col_character(),
  minute = readr::col_integer(),
  player = readr::col_character(),
  event_type = readr::col_character(),
  reason = readr::col_character()
)

CREDITED_GOAL_COLUMNS <- readr::cols(
  date = readr::col_character(),
  minute = readr::col_integer(),
  player = readr::col_character(),
  credit_to = readr::col_character(),
  reason = readr::col_character()
)

read_match_file <- function(path) {
  readr::read_csv(path, col_types = MATCH_COLUMNS) |>
    mutate(date = parse_match_date(date))
}

read_event_file <- function(path) {
  readr::read_csv(path, col_types = EVENT_COLUMNS) |>
    mutate(date = parse_match_date(date))
}

read_fixture_file <- function(path) {
  if (!file.exists(path)) {
    return(tibble(
      date = as.Date(character()),
      opponent = character(),
      dl_match_id = character(),
      kickoff = character(),
      pitch = character()
    ))
  }
  readr::read_csv(path, col_types = FIXTURE_COLUMNS) |>
    mutate(date = parse_match_date(date))
}

read_league_table_file <- function(path) {
  if (!file.exists(path)) {
    return(tibble(
      position = integer(), team = character(),
      played = integer(), won = integer(), drawn = integer(), lost = integer(),
      goals_for = integer(), goals_against = integer(),
      goal_difference = integer(), points = integer(),
      scraped_on = as.Date(character())
    ))
  }
  readr::read_csv(path, col_types = LEAGUE_TABLE_COLUMNS) |>
    mutate(scraped_on = parse_match_date(scraped_on)) |>
    arrange(position)
}

read_league_result_file <- function(path) {
  if (!file.exists(path)) {
    return(tibble(
      date = as.Date(character()),
      home_team = character(), away_team = character(),
      home_goals = integer(), away_goals = integer(),
      dl_match_id = character()
    ))
  }
  readr::read_csv(path, col_types = LEAGUE_RESULT_COLUMNS) |>
    mutate(date = parse_match_date(date))
}

# Goals credited to nobody ----
#
# Some goals count for the team and for no player: an own goal by the other side,
# and a goal by a guest who shares a first name with one of ours, which the page
# cannot tell apart from his. Both stay in match_events.csv as the page has them,
# because the sync rewrites goal rows on every run and would undo a hand edit. The
# loaded events keep the row with no player, so the goal still counts in the
# scoreline check.

# What the page writes in place of a scorer for an own goal, matched ignoring case.
OWN_GOAL_NAMES <- c("og", "o.g.", "own goal")

#' The hand-kept list of goals, and men of the match, to credit to nobody.
#'
#' Absent or empty means none. `event_type` is `goal` or `mom`; a blank one, or a
#' file without the column, means `goal`, which is all the list held at first.
read_uncredited_goal_file <- function(path) {
  # A zero-byte file has no header, and readr would name its columns X1 to X4.
  if (!file.exists(path) || file.size(path) == 0) {
    return(tibble(
      date = as.Date(character()), minute = integer(),
      player = character(), event_type = character(), reason = character()
    ))
  }
  # readr warns about a named column the file lacks, so name only those it has.
  present <- names(readr::read_csv(path, n_max = 0, show_col_types = FALSE))
  spec <- UNCREDITED_GOAL_COLUMNS
  spec$cols <- spec$cols[names(spec$cols) %in% present]
  listed <- readr::read_csv(path, col_types = spec)
  if (!"event_type" %in% names(listed)) {
    listed$event_type <- NA_character_
  }
  listed |>
    mutate(date = parse_match_date(date), event_type = coalesce(event_type, "goal")) |>
    relocate(event_type, .after = player)
}

#' For each row, how many of `events` have the same date, minute and player.
#'
#' A blank minute matches only a blank minute, so a listed row with none matches
#' every minute-less goal by that name that night, and a man of the match, which
#' never has a minute. `by` adds `event_type` where both sides carry one.
same_goal_count <- function(rows, events, by = c("date", "minute", "player")) {
  counts <- events |> count(across(all_of(by)), name = "n")
  rows |>
    select(all_of(by)) |>
    left_join(counts, by = by) |>
    pull(n) |>
    coalesce(0L)
}

UNCREDITED_KEY <- c("date", "minute", "player", "event_type")

#' Set the player to NA on own goals and on the events uncredited_goals.csv lists.
#'
#' A listed row that matches several events credits every one of them to nobody,
#' and validate_app_data() names the row.
credit_nobody <- function(events, uncredited) {
  own_goal <- events$event_type %in% "goal" & tolower(events$player) %in% OWN_GOAL_NAMES
  listed <- same_goal_count(events, uncredited, by = UNCREDITED_KEY) > 0
  events |> mutate(player = if_else(own_goal | listed, NA_character_, player))
}

# Goals credited to someone other than the page says ----
#
# The other way round from the above: a goal the page gives to nobody of ours, or
# to the wrong one, that we credit to a named player, such as an own goal the team
# has agreed was his. Kept out of match_events.csv for the same reason.

#' The hand-kept list of goals to credit to another player. Absent or empty means none.
read_credited_goal_file <- function(path) {
  if (!file.exists(path) || file.size(path) == 0) {
    return(tibble(
      date = as.Date(character()), minute = integer(), player = character(),
      credit_to = character(), reason = character()
    ))
  }
  readr::read_csv(path, col_types = CREDITED_GOAL_COLUMNS) |>
    mutate(date = parse_match_date(date))
}

#' Replace the scorer on the goals credited_goals.csv lists.
#'
#' Runs before credit_nobody(), so an own goal listed here goes to the named player
#' rather than to nobody. Matched on date, minute and the page's name, as there.
credit_to_player <- function(events, credited) {
  if (nrow(credited) == 0) {
    return(events)
  }
  credit_to <- events |>
    select(date, minute, player) |>
    left_join(
      credited |> distinct(date, minute, player, .keep_all = TRUE) |>
        select(date, minute, player, credit_to),
      by = c("date", "minute", "player")
    ) |>
    pull(credit_to)
  events |>
    mutate(player = if_else(event_type %in% "goal" & !is.na(credit_to), credit_to, player))
}

#' Add the "4-5" display string derived from the two goal columns.
#'
#' Scores are stored as two integers because that is what they are and what the
#' sync writes. The hyphenated form only ever exists to be printed, so it is
#' derived once here rather than parsed back out of a string wherever it is
#' shown.
with_result <- function(matches) {
  matches |> mutate(result = paste0(goals_for, "-", goals_against))
}

load_app_data <- function(dir = "data") {
  path <- function(...) file.path(dir, ...)

  seasons <- load_seasons(path("seasons.csv"))
  players <- readr::read_csv(path("players.csv"), col_types = PLAYER_COLUMNS)
  rosters <- readr::read_csv(path("player_seasons.csv"), col_types = ROSTER_COLUMNS)

  matches <- read_match_file(path("matches.csv")) |>
    with_result() |>
    with_season(seasons) |>
    arrange(desc(date))

  # Each listed goal is looked for among the goals as the page has them, before
  # any is credited to nobody, so that one the sync has since changed is reported.
  page_events <- read_event_file(path("match_events.csv"))
  page_goals <- page_events |> filter(event_type == "goal")
  uncredited_goals <- read_uncredited_goal_file(path("uncredited_goals.csv")) |>
    mutate(goals_matched = same_goal_count(
      pick(all_of(UNCREDITED_KEY)), page_events, by = UNCREDITED_KEY
    ))
  credited_goals <- read_credited_goal_file(path("credited_goals.csv")) |>
    mutate(goals_matched = same_goal_count(pick(date, minute, player), page_goals))

  events <- page_events |>
    credit_to_player(credited_goals) |>
    credit_nobody(uncredited_goals) |>
    with_season(seasons)

  attendance <- readr::read_csv(path("attendance.csv"), col_types = ATTENDANCE_COLUMNS) |>
    mutate(date = parse_match_date(date)) |>
    with_season(seasons)

  payments <- readr::read_csv(path("payments.csv"), col_types = PAYMENT_COLUMNS) |>
    mutate(date = parse_match_date(date)) |>
    with_season(seasons)

  fixtures <- read_fixture_file(path("fixtures.csv")) |>
    with_season(seasons) |>
    arrange(date)

  # Not season-tagged, because its season is the league's own and has nothing to
  # do with the fee seasons everything else counts in.
  league_table <- read_league_table_file(path("league_table.csv"))

  # Season-tagged inside opponent_strength(), which is where the tagging is
  # explained. Here it is just the file.
  league_results <- read_league_result_file(path("league_results.csv"))

  data <- list(
    seasons = seasons,
    players = players,
    rosters = rosters,
    matches = matches,
    events = events,
    uncredited_goals = uncredited_goals,
    credited_goals = credited_goals,
    attendance = attendance,
    payments = payments,
    fixtures = fixtures,
    league_table = league_table,
    league_results = league_results
  )

  data$problems <- validate_app_data(data)
  data$charges <- all_charges(seasons, matches, attendance, rosters)
  data$opponent_strength <- opponent_strength(league_results, seasons)
  data
}

#' Warn loudly about data that will silently produce wrong numbers.
#'
#' The problems are returned as well as warned about. A warning reaches the
#' console or the deployment log, which is exactly where nobody looks. The
#' returned vector is what the export hands the site's banner.
validate_app_data <- function(data) {
  problems <- character()
  complain <- function(problem, offenders) {
    if (length(offenders) > 0) {
      note <- paste0(problem, ": ", paste(unique(offenders), collapse = ", "))
      problems <<- c(problems, note)
      warning(note, call. = FALSE)
    }
  }

  # Matches are keyed on their date, and so is everything joined to them: a
  # second row for one date fans out every join and charges the squad twice.
  complain(
    "matches recorded more than once",
    format(data$matches$date[duplicated(data$matches$date)], "%d/%m/%Y")
  )
  # A player down twice for one night counts twice in the squad size, which
  # changes everybody's share of the fee that night.
  repeated <- data$attendance |>
    count(date, player) |>
    filter(n > 1)
  complain(
    "attendance recorded twice for the same player and date",
    paste(repeated$player, format(repeated$date, "%d/%m/%Y"))
  )

  # Anything dated before the first season has nowhere to go.
  for (table in c("matches", "attendance", "payments")) {
    complain(
      paste(table, "dated before the first season in seasons.csv"),
      format(data[[table]]$date[is.na(data[[table]]$season_id)], "%d/%m/%Y")
    )
  }
  complain(
    "attendance for a date with no match",
    format(setdiff(data$attendance$date, data$matches$date), "%d/%m/%Y")
  )
  # The other way round is the gap between the sync and the attendance being typed.
  # Such a match is charged to nobody until its attendance is in, so a forgotten one
  # would go free with nothing on the page to say so.
  complain(
    "matches with no attendance yet, so nobody is charged for them",
    format(setdiff(data$matches$date, data$attendance$date), "%d/%m/%Y")
  )
  complain(
    "attendance for an unknown player",
    setdiff(data$attendance$player, data$players$player)
  )
  complain(
    "payments from an unknown player",
    setdiff(data$payments$player, data$players$player)
  )
  complain(
    "roster entries for an unknown player",
    setdiff(data$rosters$player, data$players$player)
  )
  complain(
    "roster entries for an unknown season",
    setdiff(data$rosters$season_id, data$seasons$season_id)
  )
  complain(
    "match events for a date with no match",
    format(setdiff(data$events$date, data$matches$date), "%d/%m/%Y")
  )
  complain(
    "match events for an unknown player",
    setdiff(na.omit(data$events$player), data$players$player)
  )
  # The file holds our own events and nothing else. The sync drops the
  # opposition's, and their first names collide with ours often enough that a
  # stray row would be counted as one of ours by every tally on the site rather
  # than showing up as an error anywhere.
  complain(
    "match events for a team other than ours",
    setdiff(data$events$team, "us")
  )

  # A goal tally that disagrees with our side of the scoreline means the event
  # log is partial, and a partial log looks exactly like a complete one to
  # anything that counts it. Say so rather than let it be totted up as fact.
  # Only our own side can be checked, since theirs is not recorded.
  our_goals <- data$events |>
    filter(event_type == "goal", team == "us") |>
    count(date, name = "logged")
  mismatched <- data$matches |>
    inner_join(our_goals, by = "date") |>
    filter(logged != goals_for)
  complain(
    "goal events that do not add up to the scoreline",
    format(mismatched$date, "%d/%m/%Y")
  )
  # A listed goal is matched on its date, minute and name, so a sync that corrects
  # the minute or the name on the page credits the scorer again without a sound.
  # A row that matches more than one goal, by a blank minute or two goals by one
  # name in one minute, credits all of them to nobody, which is as quiet.
  mismatched_listings <- data$uncredited_goals |> filter(goals_matched != 1)
  complain(
    "goals in data/uncredited_goals.csv that match no goal event, or more than one",
    sprintf(
      "%s %s %s (matches %d)",
      mismatched_listings$player,
      format(mismatched_listings$date, "%d/%m/%Y"),
      case_when(
        mismatched_listings$event_type == "mom" ~ "man of the match",
        is.na(mismatched_listings$minute) ~ "no minute",
        .default = sprintf("minute %d", mismatched_listings$minute)
      ),
      mismatched_listings$goals_matched
    )
  )
  mismatched_credits <- data$credited_goals %||%
    mutate(read_credited_goal_file(""), goals_matched = integer())
  mismatched_credits <- mismatched_credits |> filter(goals_matched != 1)
  complain(
    "goals in data/credited_goals.csv that match no goal event, or more than one",
    sprintf(
      "%s %s %s (matches %d)",
      mismatched_credits$player,
      format(mismatched_credits$date, "%d/%m/%Y"),
      if_else(
        is.na(mismatched_credits$minute), "no minute",
        sprintf("minute %d", mismatched_credits$minute)
      ),
      mismatched_credits$goals_matched
    )
  )

  # A fixture whose date already has a result is a snapshot the sync has not
  # caught up with. Harmless to the record, but the home page would offer a
  # played match as the next one, so say so.
  complain(
    "fixtures dated on a match already recorded — the fixture list is stale",
    format(intersect(data$fixtures$date, data$matches$date), "%d/%m/%Y")
  )
  # Not fatal, since the table is only context. But if we have dropped out of
  # it, the page has changed shape or we have been renamed on the league site.
  if (nrow(data$league_table) > 0 && !OUR_TEAM %in% data$league_table$team) {
    complain("missing from data/league_table.csv", OUR_TEAM)
  }

  # The sync keys league results on date and the two teams, so a duplicate can
  # only come from a hand edit. It would count a match twice in the opponent
  # strength index.
  duplicated_results <- data$league_results |>
    count(date, home_team, away_team) |>
    filter(n > 1)
  complain(
    "league results recorded more than once",
    format(duplicated_results$date, "%d/%m/%Y")
  )

  # Someone who played but was not on that season's roster is charged
  # nothing, which is almost always a missing roster row rather than a freebie.
  unrostered <- data$attendance |>
    anti_join(
      data$rosters,
      by = c("season_id", "player")
    ) |>
    pull(player)
  complain("players in attendance but not on that season's roster", unrostered)

  invisible(problems)
}
