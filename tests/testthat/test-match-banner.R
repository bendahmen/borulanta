# The match banner compares the two sides of the next fixture: where each stands,
# their last three league results, what happened when we met before, and who
# leads our scoring and man of the match counts this season. These hold the
# functions behind it on small tables, so each rule has one case that breaks it.

league_result <- function(date, home, away, home_goals, away_goals) {
  tibble(
    date = as.Date(date), home_team = home, away_team = away,
    home_goals = as.integer(home_goals), away_goals = as.integer(away_goals),
    dl_match_id = paste0("m", date, home)
  )
}

meeting <- function(date, opponent, gf, ga) {
  tibble(
    date = as.Date(date), opponent = opponent,
    goals_for = as.integer(gf), goals_against = as.integer(ga),
    result = paste0(gf, "-", ga), dl_match_id = "1", season_id = "s3"
  )
}

# Team form ----

test_that("a team's results are told from its own side, newest first", {
  results <- bind_rows(
    league_result("2026-09-09", "Ball FC", "Rovers", 1, 3),
    league_result("2026-09-16", "Rovers", "Finessin FC", 2, 2),
    league_result("2026-09-23", "Finessin FC", "Ball FC", 4, 0)
  )

  rovers <- team_results(results, "Rovers")

  expect_equal(rovers$date, as.Date(c("2026-09-16", "2026-09-09")))
  expect_equal(rovers$opponent, c("Finessin FC", "Ball FC"))
  expect_equal(rovers$goals_for, c(2L, 3L))
  expect_equal(rovers$goals_against, c(2L, 1L))
  expect_equal(rovers$result, c("2-2", "3-1"))
  expect_equal(rovers$points, c(1, 3))
})

test_that("form is the last three, and fewer when fewer were played", {
  results <- bind_rows(
    league_result("2026-09-09", "Borulanta", "Ball FC", 0, 1),
    league_result("2026-09-16", "Rovers", "Borulanta", 1, 5),
    league_result("2026-09-23", "Borulanta", "Rovers", 2, 2),
    league_result("2026-09-30", "Finessin FC", "Borulanta", 3, 1),
    league_result("2026-09-30", "Ball FC", "Rovers", 0, 0)
  )

  ours <- recent_form(results, "Borulanta")
  expect_equal(ours$date, as.Date(c("2026-09-30", "2026-09-23", "2026-09-16")))
  expect_equal(ours$points, c(0, 1, 3))

  ball <- recent_form(results, "Ball FC")
  expect_equal(ball$points, c(1, 3))

  expect_equal(nrow(recent_form(results, "Nobody FC")), 0)
  expect_equal(nrow(recent_form(results[0, ], "Borulanta")), 0)
})

# Past meetings ----

test_that("past meetings are every recorded match with that opponent, newest first", {
  matches <- bind_rows(
    meeting("2026-01-07", "Finessin FC", 1, 4),
    meeting("2026-10-07", "Finessin FC", 2, 3),
    meeting("2026-10-14", "Ball FC", 3, 1),
    meeting("2025-09-10", NA, 4, 5)
  )

  met <- past_meetings(matches, "Finessin FC")

  expect_equal(met$date, as.Date(c("2026-10-07", "2026-01-07")))
  expect_equal(met$goals_for, c(2L, 1L))
  expect_equal(met$goals_against, c(3L, 4L))
  expect_equal(met$result, c("2-3", "1-4"))
  expect_equal(met$points, c(0, 0))
})

test_that("an opponent we have no record of has no meetings", {
  matches <- meeting("2025-09-10", NA, 4, 5)

  expect_equal(nrow(past_meetings(matches, "Brand New FC")), 0)
  expect_equal(nrow(past_meetings(matches[0, ], "Brand New FC")), 0)
})

# Season leaders ----

leader_events <- function(rows) {
  tibble::tribble(~date, ~player, ~event_type, ~team, !!!rows) |>
    mutate(date = as.Date(date), dl_match_id = "1", minute = 1L)
}

test_that("the top scorers are the first three of the scorer table with a goal", {
  matches <- meeting("2026-10-07", "Ball FC", 6, 0)
  attendance <- tibble(date = as.Date("2026-10-07"), player = c("Ann", "Bo", "Cy", "Di", "Ed"))
  events <- leader_events(list(
    "2026-10-07", "Ann", "goal", "us",
    "2026-10-07", "Ann", "goal", "us",
    "2026-10-07", "Bo", "goal", "us",
    "2026-10-07", "Cy", "goal", "us",
    "2026-10-07", "Di", "goal", "us",
    "2026-10-07", "Cy", "mom", "us"
  ))

  leaders <- season_leaders(events, attendance, matches)

  # Bo, Cy and Di have one each: Cy's man of the match puts him second, as in
  # the scorer table, and Bo beats Di on the name.
  expect_equal(leaders$top_scorers$player, c("Ann", "Cy", "Bo"))
  expect_equal(leaders$top_scorers$goals, c(2L, 1L, 1L))
})

test_that("a goal credited to nobody or scored against us leads nobody", {
  matches <- meeting("2026-10-07", "Ball FC", 3, 2)
  attendance <- tibble(date = as.Date("2026-10-07"), player = c("Ann", "Bo"))
  events <- leader_events(list(
    "2026-10-07", NA, "goal", "us",
    "2026-10-07", NA, "goal", "us",
    "2026-10-07", "Ann", "goal", "us",
    "2026-10-07", "Zed", "goal", "them",
    "2026-10-07", "Zed", "goal", "them",
    "2026-10-07", NA, "mom", "us"
  ))

  leaders <- season_leaders(events, attendance, matches)

  expect_equal(leaders$top_scorers$player, "Ann")
  expect_equal(nrow(leaders$most_mom), 0)
})

test_that("the most men of the match lists everyone level at the top", {
  matches <- bind_rows(
    meeting("2026-10-07", "Ball FC", 1, 0),
    meeting("2026-10-14", "Rovers", 1, 0),
    meeting("2026-10-21", "Rovers", 1, 0)
  )
  attendance <- tibble(
    date = rep(as.Date(c("2026-10-07", "2026-10-14", "2026-10-21")), each = 3),
    player = rep(c("Ann", "Bo", "Cy"), 3)
  )
  events <- leader_events(list(
    "2026-10-07", "Bo", "mom", "us",
    "2026-10-14", "Ann", "mom", "us",
    "2026-10-21", "Cy", "goal", "us"
  ))

  leaders <- season_leaders(events, attendance, matches)

  expect_equal(leaders$most_mom$player, c("Ann", "Bo"))
  expect_equal(leaders$most_mom$mom, c(1L, 1L))
})

test_that("a season with nothing on file has no leaders", {
  matches <- meeting("2026-10-07", "Ball FC", 0, 0)[0, ]
  attendance <- tibble(date = as.Date(character()), player = character())

  leaders <- season_leaders(empty_events(), attendance, matches)

  expect_equal(nrow(leaders$top_scorers), 0)
  expect_equal(nrow(leaders$most_mom), 0)
})

test_that("this season is the one that started last, whatever order the file is in", {
  seasons <- tibble(
    season_id = c("s2", "s10", "s1"),
    start_date = as.Date(c("2026-02-01", "2027-09-08", "2025-09-10"))
  )

  expect_equal(latest_season_id(seasons), "s10")
  expect_equal(latest_season_id(seasons[0, ]), NA_character_)
})
