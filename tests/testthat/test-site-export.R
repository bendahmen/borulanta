# The export is the only road from R's numbers to the static site, and the site
# has no way to notice a wrong one. So every field here is held against the
# function it came from, recomputed from R/ rather than read back through the
# export's own helpers, on the real files. expect_rows() and the
# names() checks fail on any exported field that has no source to be held against.
#
# Nothing below hard-codes a count from the data, because it runs again every
# week as the data grows. Season 3 has no OLS fit today and will have one soon.

source(here::here("scripts", "build-site-data.R"), local = TRUE)

snapshot_folder <- function(folder) {
  files <- list.files(folder, recursive = TRUE, all.files = TRUE)
  set_names(unname(tools::md5sum(file.path(folder, files))), files)
}

json_files_under <- function(root) {
  sort(list.files(root, pattern = "\\.json$", recursive = TRUE), method = "radix")
}

data_before <- snapshot_folder(here::here("data"))

run_one <- withr::local_tempdir(.local_envir = teardown_env())
run_two <- withr::local_tempdir(.local_envir = teardown_env())
built_one <- build_site_data(here::here("data"), file.path(run_one, "site"))

# The second run is in another locale where there is one, so that a date name or
# a sort order the export failed to pin shows up as a difference between the runs.
other_locale <- if ("de_DE.UTF-8" %in% system("locale -a", intern = TRUE)) {
  c(LC_TIME = "de_DE.UTF-8", LC_COLLATE = "de_DE.UTF-8")
} else {
  c(LC_TIME = Sys.getlocale("LC_TIME"), LC_COLLATE = Sys.getlocale("LC_COLLATE"))
}
built_two <- withr::with_locale(
  other_locale,
  build_site_data(here::here("data"), file.path(run_two, "site"))
)

data_after <- snapshot_folder(here::here("data"))

# Everything below is worked out in the export's locale, for the end of this file.
# The design's column order comes from base sort(), and glmnet's estimates depend
# on that order at this tolerance.
withr::local_locale(EXPORT_LOCALE)

# What the app loads: from the project root, because archived_charges() reads
# data/archive relative to the working directory.
app_data <- withr::with_dir(here::here(), suppressWarnings(load_app_data()))

read_exported <- function(...) {
  jsonlite::fromJSON(file.path(run_one, "site", ...), simplifyVector = FALSE)
}

read_generated <- function(name) read_exported("src", "generated", paste0(name, ".json"))

season_subset_ids <- function() {
  ids <- sort(app_data$seasons$season_id, method = "radix")
  unlist(
    lapply(seq_along(ids), function(size) combn(ids, size, simplify = FALSE)),
    recursive = FALSE
  )
}

read_subset <- function(ids) {
  read_exported("public", "data", "seasons", paste0(paste(ids, collapse = "-"), ".json"))
}

# The season-scoped tables the statistics read, filtered to the ticked seasons.
scoped_like_app <- function(ids) {
  list(
    matches = filter_season(app_data$matches, ids),
    attendance = filter_season(app_data$attendance, ids),
    events = filter_season(app_data$events, ids)
  )
}

expected_results <- function(ids, estimator) {
  scope <- scoped_like_app(ids)
  suppressWarnings(player_regression_results(
    scope$attendance, scope$matches, app_data$opponent_strength, estimator = estimator
  ))
}

as_number <- function(value) if (is.null(value)) NA_real_ else as.numeric(value)

numbers_of <- function(rows, field) vapply(rows, function(row) as_number(row[[field]]), numeric(1))

strings_of <- function(rows, field) {
  vapply(
    rows,
    function(row) if (is.null(row[[field]])) NA_character_ else row[[field]],
    character(1)
  )
}

round_trip <- function(document) jsonlite::fromJSON(to_json(document), simplifyVector = FALSE)

CHILD_TIMEOUT_SECONDS <- 120L

# Every child R goes through here. A stalled child comes back with status 124 instead
# of stalling the suite, and stderr is in the text, for a failing test to show. The
# profile is skipped and packages come through R_LIBS, so that no child runs renv.
run_rscript <- function(args, dir, timeout = CHILD_TIMEOUT_SECONDS) {
  output <- withr::with_dir(dir, withr::with_envvar(
    c(R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep)),
    suppressWarnings(system2(
      file.path(R.home("bin"), "Rscript"), c("--no-init-file", args),
      stdout = TRUE, stderr = TRUE, timeout = timeout
    ))
  ))
  list(status = attr(output, "status") %||% 0L, text = paste(output, collapse = "\n"))
}

fee_strings_of <- function(amounts) unname(vapply(amounts, format_fee_amount, character(1)))

# Per element and relative. An overall tolerance would pass a 6e-53 estimate
# exported as 0, and all.equal() scales by the mean of the column.
expect_same_numbers <- function(exported, expected, label, tolerance = 1e-8) {
  expected <- as.numeric(expected)
  expect_equal(is.na(exported), is.na(expected), label = paste(label, "null positions"))
  known <- !is.na(expected)
  off <- abs(exported[known] - expected[known]) > tolerance * abs(expected[known])
  expect_false(any(off), label = paste(label, "off by more than the relative tolerance"))
}

# The penny check, and tighter: these are rounded to two places, and ten
# significant digits carries that exactly.
expect_same_money <- function(exported, expected, label) {
  expect_length(exported, length(expected))
  expect_true(all(abs(exported - expected) < 1e-9), label = paste(label, "to the penny"))
}

# Rows against a frame of what they should hold, field by field. A field the frame
# does not name fails too, so nothing gets exported without a source to check it by.
expect_rows <- function(rows, expected, label = "rows") {
  expect_equal(length(rows), nrow(expected), label = paste(label, "row count"))
  if (length(rows) == 0) {
    return(invisible())
  }
  expect_setequal(names(rows[[1]]), names(expected))

  for (field in names(expected)) {
    context <- paste(label, field)
    column <- expected[[field]]
    if (is.numeric(column)) {
      expect_same_numbers(numbers_of(rows, field), column, context)
    } else if (is.logical(column)) {
      expect_equal(vapply(rows, function(row) row[[field]], logical(1)), column, label = context)
    } else {
      expect_equal(strings_of(rows, field), as.character(column), label = context)
    }
  }
}

# A small data folder for the states the real files are not in today. Two seasons,
# the second with nothing played. Ghost is a data problem: on no roster and in no
# players.csv, which validate_app_data() reports twice.
write_tiny_data <- function(with_matches = TRUE, ghost = TRUE, env = parent.frame()) {
  root <- withr::local_tempdir(.local_envir = env)
  data_dir <- file.path(root, "data")
  dir.create(data_dir)
  write_file <- function(name, ...) writeLines(c(...), file.path(data_dir, name))

  write_file(
    "seasons.csv",
    "season_id,label,start_date,fee_rules,status",
    "s1,Season 1,01/01/2026,even_split,open",
    "s2,Season 2,01/06/2030,even_split,open"
  )
  write_file("players.csv", "player,guest", "Ann,FALSE", "Bob,FALSE")
  write_file(
    "player_seasons.csv", "season_id,player,core", "s1,Ann,TRUE", "s1,Bob,TRUE"
  )
  write_file(
    "matches.csv", "date,opponent,goals_for,goals_against,dl_match_id",
    if (with_matches) c("07/01/2026,,3,1,", "14/01/2026,,2,2,")
  )
  write_file("match_events.csv", "date,dl_match_id,team,minute,event_type,player")
  write_file(
    "attendance.csv", "date,player",
    if (with_matches) {
      c(
        "07/01/2026,Ann", "07/01/2026,Bob", "14/01/2026,Ann",
        if (ghost) "14/01/2026,Ghost" else "14/01/2026,Bob"
      )
    }
  )
  write_file("payments.csv", "date,player,amount", "08/01/2026,Ann,10")
  data_dir
}

# Two seasons with enough matches for both estimators. Nothing is wrong with this one yet.
write_two_season_data <- function(env = parent.frame()) {
  data_dir <- write_tiny_data(env = env)
  write_file <- function(name, ...) writeLines(c(...), file.path(data_dir, name))
  dates <- c(
    "07/01/2026", "14/01/2026", "21/01/2026", "28/01/2026", "04/02/2026", "11/02/2026",
    "04/03/2026", "11/03/2026", "18/03/2026", "25/03/2026", "01/04/2026", "08/04/2026"
  )
  lineups <- rep(list(
    c("Ann", "Bob", "Cy"), c("Ann", "Bob", "Di"), c("Ann", "Cy", "Di"),
    c("Bob", "Cy", "Di"), c("Ann", "Bob", "Cy", "Di"), c("Ann", "Cy")
  ), 2)

  write_file(
    "seasons.csv",
    "season_id,label,start_date,fee_rules,status",
    "s1,Season 1,01/01/2026,even_split,open",
    "s2,Season 2,01/03/2026,even_split,open"
  )
  write_file("players.csv", "player,guest", paste0(c("Ann", "Bob", "Cy", "Di"), ",FALSE"))
  write_file(
    "player_seasons.csv", "season_id,player,core",
    paste0(rep(c("s1", "s2"), each = 4), ",", rep(c("Ann", "Bob", "Cy", "Di"), 2), ",TRUE")
  )
  write_file(
    "matches.csv", "date,opponent,goals_for,goals_against,dl_match_id",
    paste0(
      dates, ",,", c(3, 1, 4, 2, 5, 0, 2, 2, 6, 1, 3, 4), ",",
      c(2, 2, 1, 3, 0, 1, 1, 4, 2, 1, 3, 0), ","
    )
  )
  write_file(
    "attendance.csv", "date,player",
    unlist(map2(dates, lineups, ~ paste0(.x, ",", .y)))
  )
  data_dir
}

read_from <- function(out, ...) jsonlite::fromJSON(file.path(out, ...), simplifyVector = FALSE)

# Files ----

test_that("every combination of seasons has a file and nothing else does", {
  ids <- app_data$seasons$season_id
  expected <- paste0(map_chr(season_subset_ids(), paste, collapse = "-"), ".json")

  # 7 today.
  expect_length(expected, 2^length(ids) - 1)
  expect_setequal(
    list.files(file.path(run_one, "site", "public", "data", "seasons")),
    expected
  )
  expect_setequal(read_generated("meta")$subset_files, expected)
  expect_setequal(
    list.files(file.path(run_one, "site", "src", "generated")),
    c(
      "meta.json", "fixtures.json", "league.json", "fees.json", "matches.json",
      "banners.json"
    )
  )
})

test_that("a child R that stalls is cut off, and one that fails says why", {
  stalled <- run_rscript(c("-e", shQuote("Sys.sleep(60)")), tempdir(), timeout = 1L)
  expect_equal(stalled$status, 124L, info = stalled$text)

  failed <- run_rscript(c("-e", shQuote("stop('said on stderr')")), tempdir())
  expect_equal(failed$status, 1L, info = failed$text)
  expect_match(failed$text, "said on stderr", fixed = TRUE)
})

test_that("a stale file from an earlier run does not survive", {
  # A renamed season would otherwise leave its old file there to be fetched.
  out <- withr::local_tempdir()
  stale <- file.path(out, "public", "data", "seasons", "s99.json")
  dir.create(dirname(stale), recursive = TRUE)
  writeLines("{}", stale)

  build_site_data(write_tiny_data(), out)

  expect_false(file.exists(stale))
})

test_that("two runs are byte-identical across every file, in any locale", {
  files_one <- json_files_under(run_one)
  expect_equal(files_one, json_files_under(run_two))
  expect_gt(length(files_one), 0)

  for (file_name in files_one) {
    expect_identical(
      readBin(file.path(run_one, file_name), "raw", n = 1e8),
      readBin(file.path(run_two, file_name), "raw", n = 1e8),
      label = file_name
    )
  }
})

test_that("the export changes nothing under data/", {
  expect_identical(data_after, data_before)
})

test_that("files are UTF-8, end in one newline and hold no negative zero", {
  for (file_name in json_files_under(run_one)) {
    bytes <- readBin(file.path(run_one, file_name), "raw", n = 1e8)
    text <- rawToChar(bytes)
    Encoding(text) <- "UTF-8"

    expect_true(validUTF8(text), label = file_name)
    expect_equal(tail(bytes, 1), charToRaw("\n"), label = file_name)
    expect_false(identical(tail(bytes, 2)[[1]], charToRaw("\n")), label = file_name)
    expect_false(grepl("<U+", text, fixed = TRUE), label = file_name)
    expect_false(grepl(": -0,?\n", text), label = paste(file_name, "negative zero"))
  }
  fees <- rawToChar(readBin(
    file.path(run_one, "site", "src", "generated", "fees.json"), "raw", n = 1e8
  ))
  expect_match(fees, "\xc2\xa3", fixed = TRUE, useBytes = TRUE)
})

test_that("to_json keeps arrays as arrays and small numbers as numbers", {
  json <- to_json(list(
    one = I("s1"), none = I(character()), rows = tibble(x = numeric()),
    row = tibble(x = 1, y = NA_character_), nothing = NULL, missing = NA_character_,
    tiny = 5.932243214e-53, money = 1234.56, negative_zero = -0
  ))
  parsed <- jsonlite::fromJSON(json, simplifyVector = FALSE)

  expect_match(json, '"one": ["s1"]', fixed = TRUE)
  expect_match(json, '"none": []', fixed = TRUE)
  expect_match(json, '"rows": []', fixed = TRUE)
  expect_length(parsed$row, 1)
  expect_true("y" %in% names(parsed$row[[1]]))
  expect_null(parsed$row[[1]]$y)
  expect_true(all(c("nothing", "missing") %in% names(parsed)))
  expect_lt(abs(parsed$tiny - 5.932243214e-53) / 5.932243214e-53, 1e-8)
  expect_equal(parsed$money, 1234.56)
  expect_match(json, '"negative_zero": 0\n', fixed = TRUE)
})

# Scoping ----

test_that("a subset filters every season-scoped table to its seasons", {
  # Not visible through the statistics alone: scorer_table() and player_profile()
  # filter events to the covered dates themselves, so most windows would come out
  # the same with events left unscoped.
  for (ids in season_subset_ids()) {
    scope <- scope_to_seasons(app_data, ids)
    for (table in c("matches", "attendance", "events", "payments", "charges")) {
      expect_true(all(scope[[table]]$season_id %in% ids), label = table)
      expect_equal(nrow(scope[[table]]), sum(app_data[[table]]$season_id %in% ids), label = table)
    }
  }
})

# Regressions ----

test_that("each subset holds both estimators and all four outcomes", {
  for (ids in season_subset_ids()) {
    exported <- read_subset(ids)
    expect_setequal(names(exported), c(
      "season_ids", "has_matches", "regression", "matches", "season_form", "match_details",
      "scorers", "opponent_record", "attendance_list", "profiles"
    ))
    expect_setequal(names(exported$regression), c("ols", "ridge"))
    expect_equal(unlist(exported$season_ids), ids)
    # Parsed without simplifying, a JSON array is a list whatever its length.
    expect_type(exported$season_ids, "list")
    expect_type(exported$scorers$coverage$dates, "list")
    expect_equal(exported$has_matches, nrow(scoped_like_app(ids)$matches) > 0)

    for (estimator in c("ols", "ridge")) {
      label <- paste(c(ids, estimator), collapse = " ")
      results <- expected_results(ids, estimator)
      block <- exported$regression[[estimator]]

      expect_setequal(names(block), c(
        "has_regression", "min_appearances", "opponent_coverage", "players"
      ))
      expect_equal(block$has_regression, nrow(results) > 0, label = label)
      expect_equal(block$min_appearances, MIN_REGRESSION_APPEARANCES, label = label)
      expect_length(block$players, n_distinct(results$player))
      for (row in block$players) {
        expect_setequal(names(row), c("player", "appearances", "outcomes"))
        expect_equal(names(row$outcomes), REGRESSION_OUTCOMES, label = label)
        for (this_outcome in REGRESSION_OUTCOMES) {
          expect_setequal(names(row$outcomes[[this_outcome]]), c(
            "estimate", "std_error", "conf_low", "conf_high", "p_value", "display"
          ))
        }
      }
    }
  }
})

test_that("a window with no fit is empty rather than zero, under that estimator alone", {
  # Season 3 alone until it has enough matches: OLS has no residual degrees of
  # freedom and ridge is defined anyway. Worked out from the function, so that
  # this stays true of whichever windows that describes.
  for (ids in season_subset_ids()) {
    exported <- read_subset(ids)
    for (estimator in c("ols", "ridge")) {
      if (nrow(expected_results(ids, estimator)) == 0) {
        block <- exported$regression[[estimator]]
        expect_false(block$has_regression)
        expect_length(block$players, 0)
      }
    }
  }
})

test_that("every regression number equals player_regression_results()", {
  for (ids in season_subset_ids()) {
    exported <- read_subset(ids)
    for (estimator in c("ols", "ridge")) {
      results <- expected_results(ids, estimator)

      for (row in exported$regression[[estimator]]$players) {
        for (this_outcome in REGRESSION_OUTCOMES) {
          expected <- results |> filter(player == row$player, outcome == this_outcome)
          expect_equal(nrow(expected), 1L)
          for (column in c("estimate", "std_error", "conf_low", "conf_high", "p_value")) {
            expect_same_numbers(
              as_number(row$outcomes[[this_outcome]][[column]]), expected[[column]],
              paste(c(ids, estimator, row$player, this_outcome, column), collapse = " ")
            )
          }
          expect_equal(row$appearances, expected$appearances)
        }
      }
    }
  }
})

test_that("rows and their display strings are player_regression_table()", {
  for (ids in season_subset_ids()) {
    exported <- read_subset(ids)
    for (estimator in c("ols", "ridge")) {
      results <- expected_results(ids, estimator)
      rows <- exported$regression[[estimator]]$players
      if (nrow(results) == 0) next
      shown <- player_regression_table(results)

      expect_equal(strings_of(rows, "player"), shown$Player)
      expect_equal(numbers_of(rows, "appearances"), as.numeric(shown$Appearances))
      for (this_outcome in REGRESSION_OUTCOMES) {
        expect_equal(
          vapply(rows, function(row) row$outcomes[[this_outcome]]$display, character(1)),
          shown[[this_outcome]]
        )
      }
    }
  }
})

test_that("the opponent coverage is opponent_coverage()", {
  for (ids in season_subset_ids()) {
    exported <- read_subset(ids)
    scope <- scoped_like_app(ids)
    coverage <- opponent_coverage(scope$matches, app_data$opponent_strength)
    for (estimator in c("ols", "ridge")) {
      block <- exported$regression[[estimator]]
      expect_equal(block$opponent_coverage$observed, coverage$observed)
      expect_equal(block$opponent_coverage$total, coverage$total)
    }
  }
})

# Everything else the season picker scopes ----

test_that("matches come newest first", {
  for (ids in season_subset_ids()) {
    matches <- scoped_like_app(ids)$matches
    rows <- read_subset(ids)$matches
    expected <- match_outcomes(matches) |> arrange(desc(date))

    expect_rows(rows, tibble(
      date = format(expected$date, "%Y-%m-%d"),
      season_id = expected$season_id,
      opponent = expected$opponent,
      result = expected$result,
      goals_for = expected$goals_for,
      goals_against = expected$goals_against,
      goal_difference = expected$goal_difference,
      points = expected$points
    ), paste(ids, collapse = "-"))
  }
})

test_that("season form and lineups equal the functions they come from", {
  for (ids in season_subset_ids()) {
    scope <- scoped_like_app(ids)
    exported <- read_subset(ids)
    form <- season_form_data(scope$attendance, scope$matches)

    expect_rows(
      exported$season_form,
      form |>
        transmute(
          date = format(date, "%Y-%m-%d"), opponent, result, points, goals_scored,
          goals_conceded, goal_difference, squad_size, rolling_points, rolling_goals_scored,
          rolling_goals_conceded, rolling_goal_difference, rolling_squad_size
        ),
      "season form"
    )

    expect_equal(
      strings_of(exported$match_details, "date"),
      format(sort(form$date, decreasing = TRUE), "%Y-%m-%d")
    )
    for (detail in exported$match_details) {
      expected <- match_detail_data(form, scope$attendance, detail$date)
      expect_setequal(names(detail), c("date", "lineup"))
      expect_rows(detail$lineup, expected$lineup, paste(detail$date, "lineup"))
    }
  }
})

test_that("scorers, opponents and the roster equal the functions they come from", {
  for (ids in season_subset_ids()) {
    scope <- scoped_like_app(ids)
    exported <- read_subset(ids)

    scorers <- scorer_table(scope$events, scope$attendance, scope$matches)
    coverage <- event_coverage(scope$matches)
    expect_setequal(names(exported$scorers), c("rows", "coverage"))
    expect_rows(
      exported$scorers$rows,
      scorers |> mutate(goals_per_appearance_display = format_rate(goals_per_appearance)),
      "scorers"
    )
    expect_setequal(names(exported$scorers$coverage), c("observed", "total", "dates"))
    expect_equal(exported$scorers$coverage$observed, coverage$observed)
    expect_equal(exported$scorers$coverage$total, coverage$total)
    expect_equal(
      as.character(unlist(exported$scorers$coverage$dates)),
      format(sort(coverage$dates, decreasing = TRUE), "%Y-%m-%d")
    )

    expect_rows(
      exported$opponent_record,
      opponent_record(scope$matches) |>
        mutate(points_per_match_display = format_rate(points_per_match)),
      "opponent record"
    )

    expect_rows(
      exported$attendance_list,
      create_attendance_list(scope$attendance, scope$matches),
      "attendance list"
    )
  }
})

test_that("every roster player has a profile, with its display strings and its timeline", {
  for (ids in season_subset_ids()) {
    scope <- scoped_like_app(ids)
    exported <- read_subset(ids)
    roster <- create_attendance_list(scope$attendance, scope$matches)

    expect_equal(
      strings_of(exported$profiles, "player"),
      sort(roster$player, method = "radix")
    )

    for (row in exported$profiles) {
      profile <- player_profile(row$player, scope$attendance, scope$matches, scope$events)
      label <- paste(c(ids, row$player), collapse = " ")

      expect_rows(
        list(row[setdiff(names(row), c("present", "absent", "timeline"))]),
        tibble(
          player = profile$player,
          matches = profile$matches,
          appearances = profile$appearances,
          attendance_rate = profile$attendance_rate,
          turnout_display = format_turnout(profile$attendance_rate),
          last_appearance = format(profile$last_appearance, "%Y-%m-%d"),
          differential = profile$differential,
          differential_display = format_gap(profile$differential),
          goals = profile$goals,
          mom = profile$mom,
          covered = profile$covered
        ),
        label
      )
      expect_rows(
        list(row$present),
        profile$present |> mutate(points_per_match_display = format_rate(points_per_match)),
        paste(label, "present")
      )
      expect_rows(
        list(row$absent),
        profile$absent |> mutate(points_per_match_display = format_rate(points_per_match)),
        paste(label, "absent")
      )
      expect_rows(
        row$timeline, profile$timeline |> mutate(date = format(date, "%Y-%m-%d")),
        paste(label, "timeline")
      )
    }
  }
})

# Fees ----

test_that("every balance equals all_player_balances() to the penny", {
  fees <- read_generated("fees")
  expected <- all_player_balances(app_data$charges, app_data$payments)

  # Closed seasons are read from the archive relative to the working directory,
  # and this test does not run from the project root. This is what would go.
  expect_gt(sum(app_data$charges$season_id %in% c("s1", "s2")), 0)

  expect_setequal(names(fees), c("fee_players", "balances", "totals", "overviews"))
  expect_equal(strings_of(fees$balances, "player"), expected$player)
  expect_same_money(numbers_of(fees$balances, "charges"), expected$charges, "charges")
  expect_same_money(numbers_of(fees$balances, "payments"), expected$payments, "payments")
  expect_same_money(numbers_of(fees$balances, "balance"), expected$balance, "balance")

  expect_rows(fees$balances, tibble(
    player = expected$player,
    charges = expected$charges,
    charges_display = fee_strings_of(expected$charges),
    payments = expected$payments,
    payments_display = fee_strings_of(expected$payments),
    last_payment = format(expected$last_payment, "%Y-%m-%d"),
    balance = expected$balance,
    balance_display = fee_strings_of(expected$balance)
  ), "balances")
})

# Fees > Everyone and FeeCard's balance read the first, and FeeCard's breakdown the second.
# One rounds before subtracting and the other after, so a half-penny can part them.
test_that("all_player_balances() and player_fee_overview() give every player one balance", {
  balances <- all_player_balances(app_data$charges, app_data$payments)
  expect_equal(fee_strings_of(balances$balance), map_chr(balances$player, ~ format_fee_amount(player_fee_overview(.x, app_data$charges, app_data$payments, app_data$seasons)$balance)))
})

test_that("the totals equal balance_totals()", {
  totals <- read_generated("fees")$totals
  expected <- balance_totals(all_player_balances(app_data$charges, app_data$payments))

  expect_same_money(totals$outstanding, expected$outstanding, "outstanding")
  expect_same_money(totals$credit, expected$credit, "credit")
  expect_same_money(totals$net, expected$net, "net")
  expect_rows(list(totals), tibble(
    outstanding = expected$outstanding,
    outstanding_display = format_fee_amount(expected$outstanding),
    credit = expected$credit,
    credit_display = format_fee_amount(expected$credit),
    net = expected$net,
    net_display = format_fee_amount(expected$net),
    settled = expected$settled
  ), "totals")
})

test_that("each player's charges and payments equal player_fee_overview()", {
  fees <- read_generated("fees")
  everyone <- union(
    app_data$rosters |> pull(player),
    all_player_balances(app_data$charges, app_data$payments)$player
  )
  expect_equal(strings_of(fees$overviews, "player"), sort(everyone, method = "radix"))

  for (row in fees$overviews) {
    expected <- player_fee_overview(
      row$player, app_data$charges, app_data$payments, app_data$seasons
    )
    charges <- expected$match_charges
    payments <- expected$payment_history

    expect_setequal(names(row), c(
      "player", "total_charges", "total_charges_display", "total_payments",
      "total_payments_display", "balance", "balance_display", "match_charges", "payment_history"
    ))
    expect_same_money(row$total_charges, expected$total_charges, row$player)
    expect_same_money(row$total_payments, expected$total_payments, row$player)
    expect_same_money(row$balance, expected$balance, row$player)
    expect_equal(row$total_charges_display, format_fee_amount(expected$total_charges))
    expect_equal(row$total_payments_display, format_fee_amount(expected$total_payments))
    expect_equal(row$balance_display, format_fee_amount(expected$balance))

    expect_rows(row$match_charges, tibble(
      date = format(charges$date, "%Y-%m-%d"),
      season = charges$season,
      result = charges$result,
      played = charges$played,
      squad_size = charges$squad_size,
      charge = charges$charge,
      charge_display = fee_strings_of(charges$charge),
      explanation = charges$explanation
    ), paste(row$player, "charges"))
    expect_rows(row$payment_history, tibble(
      date = format(payments$date, "%Y-%m-%d"),
      amount = payments$amount,
      amount_display = fee_strings_of(payments$amount)
    ), paste(row$player, "payments"))
  }
})

test_that("fee_players is everyone on any season's roster", {
  fees <- read_generated("fees")
  expected <- app_data$rosters |> pull(player) |> unique() |> sort()
  expect_equal(unlist(fees$fee_players), expected)
})

# Fixtures, whatever today is ----

crafted_fixture_data <- function() {
  list(
    fixtures = tibble(
      date = as.Date(c("2031-03-05", "2001-01-03", "2031-03-12", "2031-03-19")),
      opponent = c("Rovers", "Long Gone", "Already Played", NA_character_),
      kickoff = c("20:00", "19:00", "19:40", NA_character_),
      pitch = c("Pitch 1", "Front Pitch", "Pitch 1", NA_character_)
    ),
    matches = tibble(date = as.Date("2031-03-12")),
    league_table = tibble(
      team = c("Rovers", "Borulanta"), position = 1:2, played = c(4L, 4L),
      goal_difference = c(5L, -5L), points = c(10L, 3L),
      scraped_on = as.Date("2031-03-01")
    )
  )
}

test_that("the fixtures hold every unplayed fixture, whatever today is", {
  exported <- to_json(export_fixtures(crafted_fixture_data())) |>
    jsonlite::fromJSON(simplifyVector = FALSE)
  rows <- exported$fixtures

  # In date order, the one that is years old included: filtering on today is the
  # browser's job, because a static build would freeze the answer.
  expect_equal(strings_of(rows, "date"), c("2001-01-03", "2031-03-05", "2031-03-19"))
  expect_true(exported$have_fixtures)

  expect_equal(rows[[2]]$opponent, "Rovers")
  expect_equal(rows[[2]]$kickoff, "20:00")
  expect_equal(rows[[2]]$pitch, "Pitch 1")
  expect_equal(rows[[2]]$position, 1)
  expect_equal(rows[[2]]$goal_difference, 5)
  expect_equal(rows[[2]]$points, 10)
})

test_that("a fixture dated on a recorded match is left out", {
  rows <- export_fixtures(crafted_fixture_data())$fixtures
  expect_false("Already Played" %in% rows$opponent)
  expect_false("2031-03-12" %in% rows$date)
})

test_that("a fixture the standings do not carry keeps its row, with those columns empty", {
  rows <- to_json(export_fixtures(crafted_fixture_data())) |>
    jsonlite::fromJSON(simplifyVector = FALSE)
  long_gone <- rows$fixtures[[1]]
  unnamed <- rows$fixtures[[3]]

  expect_equal(long_gone$opponent, "Long Gone")
  expect_null(long_gone$position)
  expect_equal(long_gone$kickoff, "19:00")
  expect_null(unnamed$opponent)
  expect_null(unnamed$kickoff)
  expect_null(unnamed$pitch)
})

test_that("the real fixtures equal run_in() from the far past", {
  rows <- read_generated("fixtures")$fixtures
  expected <- run_in(
    app_data$fixtures, app_data$matches, app_data$league_table,
    today = as.Date("1900-01-01")
  ) |>
    left_join(
      app_data$fixtures |> select(date, opponent, kickoff, pitch),
      by = c("date", "opponent")
    ) |>
    arrange(date, opponent)
  # With today's date it can only be fewer.
  live <- run_in(app_data$fixtures, app_data$matches, app_data$league_table)
  expect_gte(length(rows), nrow(live))

  expect_rows(rows, tibble(
    date = format(expected$date, "%Y-%m-%d"),
    opponent = expected$opponent,
    kickoff = expected$kickoff,
    pitch = expected$pitch,
    position = expected$position,
    played = expected$played,
    goal_difference = expected$goal_difference,
    points = expected$points
  ), "fixtures")
})

test_that("the fixtures carry the scrape date the browser judges staleness by", {
  exported <- read_generated("fixtures")

  expect_setequal(names(exported), c("have_fixtures", "scraped_on", "fixtures"))
  expect_equal(exported$have_fixtures, nrow(app_data$fixtures) > 0)
  expect_equal(exported$scraped_on, format(max(app_data$league_table$scraped_on), "%Y-%m-%d"))

  none <- crafted_fixture_data()
  none$league_table <- none$league_table[0, ]
  expect_null(round_trip(export_fixtures(none))$scraped_on)
})

# The match banner ----

#' A banner side as the export should hold it, recomputed from R/.
expected_side <- function(team) {
  standing <- app_data$league_table |> filter(.data$team == .env$team)
  list(
    position = if (nrow(standing) > 0) standing$position[[1]] else NULL,
    points = if (nrow(standing) > 0) standing$points[[1]] else NULL,
    form = recent_form(app_data$league_results, team) |>
      mutate(date = format(date, "%Y-%m-%d"))
  )
}

expect_side <- function(side, team, label) {
  expected <- expected_side(team)
  expect_setequal(names(side), c("team", "position", "points", "form"))
  expect_equal(side$team, team, label = paste(label, "team"))
  expect_equal(side$position, expected$position, label = paste(label, "position"))
  expect_equal(side$points, expected$points, label = paste(label, "points"))
  expect_rows(side$form, expected$form, paste(label, "form"))
}

test_that("each real fixture's banner equals the standings, form and meetings in R", {
  banners <- read_generated("banners")
  fixtures <- read_generated("fixtures")$fixtures

  expect_setequal(names(banners), c("season_id", "top_scorers", "most_mom", "fixtures"))
  # One banner per unplayed fixture, whatever today is, in the same order.
  expect_equal(strings_of(banners$fixtures, "date"), strings_of(fixtures, "date"))
  expect_equal(strings_of(banners$fixtures, "opponent"), strings_of(fixtures, "opponent"))

  for (banner in banners$fixtures) {
    label <- paste(banner$date, banner$opponent)
    listed <- app_data$fixtures |> filter(date == as.Date(banner$date))
    expect_setequal(
      names(banner), c("date", "opponent", "kickoff", "pitch", "us", "them", "meetings")
    )
    expect_equal(banner$kickoff, listed$kickoff[[1]], label = paste(label, "kickoff"))
    expect_equal(banner$pitch, listed$pitch[[1]], label = paste(label, "pitch"))
    expect_side(banner$us, OUR_TEAM, paste(label, "us"))
    expect_side(banner$them, banner$opponent, paste(label, "them"))
    expect_rows(
      banner$meetings,
      past_meetings(app_data$matches, banner$opponent) |>
        mutate(date = format(date, "%Y-%m-%d")),
      paste(label, "meetings")
    )
  }
})

test_that("the season's leaders are season_leaders() over the season that started last", {
  banners <- read_generated("banners")
  season <- app_data$seasons |> slice_max(start_date, n = 1)
  scope <- scoped_like_app(season$season_id)
  leaders <- season_leaders(scope$events, scope$attendance, scope$matches)

  expect_equal(banners$season_id, season$season_id)
  expect_rows(banners$top_scorers, leaders$top_scorers, "top scorers")
  expect_rows(banners$most_mom, leaders$most_mom, "most man of the match")
  expect_lte(length(banners$top_scorers), 3)
})

test_that("the banners say nothing about money", {
  text <- paste(
    readLines(file.path(run_one, "site", "src", "generated", "banners.json")),
    collapse = "\n"
  )
  expect_false(grepl("charge|payment|balance|amount|fee|\u00a3", text, ignore.case = TRUE))
})

crafted_banner_data <- function() {
  data <- crafted_fixture_data()
  data$fixtures <- data$fixtures |> mutate(dl_match_id = "1")
  data$seasons <- tibble(
    season_id = c("s1", "s2"), label = c("Season 1", "Season 2"),
    start_date = as.Date(c("2030-01-01", "2031-01-01"))
  )
  data$matches <- tibble(
    date = as.Date(c("2030-06-04", "2031-02-05", "2031-03-12")),
    opponent = c("Rovers", "Rovers", NA_character_),
    goals_for = c(1L, 4L, 2L), goals_against = c(2L, 4L, 0L),
    dl_match_id = c("1", "2", "3"), season_id = c("s1", "s2", "s2")
  ) |> with_result()
  data$attendance <- tibble(date = as.Date("2031-02-05"), player = "Ann", season_id = "s2")
  data$events <- tibble(
    date = as.Date(c("2030-06-04", "2031-02-05")), dl_match_id = c("1", "2"),
    team = "us", minute = 1L, event_type = "goal", player = c("Old Hand", "Ann"),
    season_id = c("s1", "s2")
  )
  data$league_results <- tibble(
    date = as.Date("2031-02-05"), home_team = "Borulanta", away_team = "Rovers",
    home_goals = 4L, away_goals = 4L, dl_match_id = "2"
  )
  data
}

test_that("a crafted fixture list gets a banner each, with what is known of each side", {
  banners <- round_trip(export_banners(crafted_banner_data()))
  fixtures <- banners$fixtures

  expect_equal(strings_of(fixtures, "date"), c("2001-01-03", "2031-03-05", "2031-03-19"))

  rovers <- fixtures[[2]]
  expect_equal(rovers$kickoff, "20:00")
  expect_equal(rovers$pitch, "Pitch 1")
  expect_equal(rovers$us$position, 2)
  expect_equal(rovers$us$points, 3)
  expect_equal(rovers$them$position, 1)
  expect_equal(rovers$them$points, 10)
  # One result is still an array, from each side.
  expect_length(rovers$us$form, 1)
  expect_equal(rovers$us$form[[1]]$result, "4-4")
  expect_equal(rovers$them$form[[1]]$opponent, "Borulanta")
  expect_equal(strings_of(rovers$meetings, "date"), c("2031-02-05", "2030-06-04"))
  expect_equal(numbers_of(rovers$meetings, "points"), c(1, 0))

  # Only this season's goals count: Old Hand scored in the season before.
  expect_equal(banners$season_id, "s2")
  expect_equal(strings_of(banners$top_scorers, "player"), "Ann")
  expect_length(banners$most_mom, 0)
})

test_that("an opponent we know nothing about has empty sides and a first meeting", {
  long_gone <- round_trip(export_banners(crafted_banner_data()))$fixtures[[1]]

  expect_equal(long_gone$opponent, "Long Gone")
  expect_equal(long_gone$them$team, "Long Gone")
  expect_null(long_gone$them$position)
  expect_null(long_gone$them$points)
  expect_length(long_gone$them$form, 0)
  expect_length(long_gone$meetings, 0)

  unnamed <- round_trip(export_banners(crafted_banner_data()))$fixtures[[3]]
  expect_null(unnamed$opponent)
  expect_length(unnamed$meetings, 0)
})

test_that("an empty fixture list has no banners", {
  data <- crafted_banner_data()
  data$fixtures <- data$fixtures[0, ]

  expect_length(round_trip(export_banners(data))$fixtures, 0)
})

# League and meta ----

test_that("league rows and the scrape date come from the table", {
  league <- read_generated("league")
  standings <- app_data$league_table

  expect_setequal(names(league), c("scraped_on", "rows"))
  expect_rows(
    league$rows, standings |> mutate(scraped_on = format(scraped_on, "%Y-%m-%d")), "league"
  )
  expect_equal(league$scraped_on, format(max(standings$scraped_on), "%Y-%m-%d"))
})

test_that("meta carries what the app holds as constants", {
  meta <- read_generated("meta")

  expect_setequal(names(meta), c(
    "data_hash", "our_team", "min_regression_appearances", "stale_fixtures_days",
    "seasons", "subset_files", "problems", "freshness"
  ))
  expect_equal(meta$our_team, OUR_TEAM)
  expect_equal(meta$min_regression_appearances, MIN_REGRESSION_APPEARANCES)
  expect_equal(meta$stale_fixtures_days, STALE_FIXTURES_DAYS)
  expect_equal(as.character(unlist(meta$problems)), as.character(app_data$problems))
  expect_equal(meta$freshness, list(
    last_result = format(max(app_data$matches$date), "%Y-%m-%d"),
    scraped_on = format(max(app_data$league_table$scraped_on), "%Y-%m-%d")
  ))

  spans <- season_span(app_data$seasons, app_data$matches) |> arrange(desc(start_date))
  expect_rows(
    meta$seasons,
    spans |> mutate(across(c(start_date, first_match, last_match), ~ format(.x, "%Y-%m-%d"))),
    "seasons"
  )
})

test_that("season_span() gives each season its first and last match, or none", {
  seasons <- tibble(
    season_id = c("s1", "s2"), label = c("Season 1", "Season 2"),
    start_date = as.Date(c("2026-01-01", "2026-06-01"))
  )
  matches <- tibble(
    date = as.Date(c("2025-12-01", "2026-01-07", "2026-03-04", "2026-02-11")),
    season_id = c(NA, "s1", "s1", "s1")
  )
  spans <- season_span(seasons, matches)

  expect_equal(spans$first_match, as.Date(c("2026-01-07", NA)))
  expect_equal(spans$last_match, as.Date(c("2026-03-04", NA)))
})

test_that("the display strings round as R does and keep a missing value missing", {
  expect_equal(format_rate(c(0.5, 2 / 3, 3, NA)), c("0.5", "0.67", "3", NA))
  # Always two places, and the sign is in the words around it.
  expect_equal(format_gap(c(-0.4, 1 / 3, 0, 12.345, NA)), c("0.40", "0.33", "0.00", "12.35", NA))
  # As format(round(abs(x), 2), nsmall = 2) gives it, one value at a time.
  gaps <- c(-0.947, 0.005, 1.5, -2)
  expect_equal(format_gap(gaps), map_chr(gaps, ~ format(round(abs(.x), 2), nsmall = 2)))
  # R's round() takes a tie to the even number, so 12.5% shows as 12%.
  expect_equal(format_turnout(c(0.125, 3 / 7, 1, NA)), c("12%", "43%", "100%", NA))
})

# The stale-deploy check ----

# From the definition in the script, sharing none of its code: the file hashes
# and the final hash through tools rather than digest.
independent_hash <- function(data_dir) {
  paths <- c(
    Sys.glob(file.path(data_dir, "*.csv")), Sys.glob(file.path(data_dir, "archive", "*.csv"))
  )
  relative <- substring(paths, nchar(dirname(data_dir)) + 2L)
  in_order <- order(relative, method = "radix")
  manifest <- paste0(
    relative[in_order], "\n", unname(tools::sha256sum(paths[in_order])), "\n",
    collapse = ""
  )
  manifest_file <- withr::local_tempfile()
  writeBin(charToRaw(manifest), manifest_file)
  unname(tools::sha256sum(manifest_file))
}

copied_data <- function(env = parent.frame()) {
  root <- withr::local_tempdir(.local_envir = env)
  file.copy(here::here("data"), root, recursive = TRUE)
  file.path(root, "data")
}

test_that("data_hash follows its definition", {
  meta <- read_generated("meta")

  expect_equal(meta$data_hash, independent_hash(here::here("data")))
  expect_match(meta$data_hash, "^[0-9a-f]{64}$")
  expect_equal(meta$data_hash, built_one$data_hash)
})

test_that("a plain Node script reproduces data_hash", {
  skip_if(Sys.which("node") == "", "node is not on the path")

  script <- withr::local_tempfile(fileext = ".js")
  writeLines(c(
    "const fs = require('node:fs'), crypto = require('node:crypto'), path = require('node:path');",
    "const root = process.argv[2];",
    "const sha = (bytes) => crypto.createHash('sha256').update(bytes).digest('hex');",
    "const csvs = (dir) => fs.readdirSync(path.join(root, dir))",
    "  .filter((name) => name.endsWith('.csv') && !name.startsWith('.'))",
    "  .map((name) => `${dir}/${name}`);",
    "const files = [...csvs('data'), ...csvs('data/archive')].sort();",
    "console.log(sha(files.map((file) =>",
    "  `${file}\\n${sha(fs.readFileSync(path.join(root, file)))}\\n`).join('')));"
  ), script)

  from_node <- system2(
    "node", c(shQuote(script), shQuote(here::here())),
    stdout = TRUE, timeout = CHILD_TIMEOUT_SECONDS
  )
  expect_equal(from_node, read_generated("meta")$data_hash)
})

test_that("data_hash changes when any CSV changes, and only then", {
  data_dir <- copied_data()
  original <- data_hash(data_dir)
  expect_equal(original, independent_hash(data_dir))
  # The path is hashed relative to the repository, so a copy elsewhere agrees.
  expect_equal(original, data_hash(here::here("data")))

  writeLines("not data", file.path(data_dir, "notes.txt"))
  expect_equal(data_hash(data_dir), original)

  cat("04/11/2026,Ben,1\n", file = file.path(data_dir, "payments.csv"), append = TRUE)
  changed <- data_hash(data_dir)
  expect_false(identical(changed, original))
  expect_equal(changed, independent_hash(data_dir))

  # The superset of the plan's wording: a stale ledger has to be caught too.
  cat("\n", file = file.path(data_dir, "archive", "charges_s1.csv"), append = TRUE)
  expect_false(identical(data_hash(data_dir), changed))
})

# A window with nothing in it ----

test_that("a season with no matches exports empty states rather than zeros", {
  data_dir <- write_tiny_data()
  out <- withr::local_tempdir()
  expect_no_warning(build_site_data(data_dir, out))

  empty <- jsonlite::fromJSON(
    file.path(out, "public", "data", "seasons", "s2.json"), simplifyVector = FALSE
  )
  expect_equal(unlist(empty$season_ids), "s2")
  expect_false(empty$has_matches)
  expect_false(empty$regression$ols$has_regression)
  expect_false(empty$regression$ridge$has_regression)
  expect_length(empty$regression$ols$players, 0)
  expect_length(empty$regression$ridge$players, 0)
  for (field in c("matches", "season_form", "match_details", "opponent_record",
                  "attendance_list", "profiles")) {
    expect_length(empty[[field]], 0)
  }
  expect_length(empty$scorers$rows, 0)
  expect_equal(empty$scorers$coverage$observed, 0)

  # The raw text as well: an empty array has to be [] and not {} in the file.
  text <- paste(readLines(file.path(out, "public", "data", "seasons", "s2.json")), collapse = "\n")
  expect_match(text, '"matches": []', fixed = TRUE)
  expect_match(text, '"profiles": []', fixed = TRUE)
})

test_that("a problem in the data reaches the banner and does not stop the export", {
  data_dir <- write_tiny_data()
  out <- withr::local_tempdir()
  build_site_data(data_dir, out)

  meta <- jsonlite::fromJSON(
    file.path(out, "src", "generated", "meta.json"), simplifyVector = FALSE
  )
  problems <- unlist(meta$problems)
  expect_true("attendance for an unknown player: Ghost" %in% problems)

  # A lone problem is still a list of problems for the banner to loop over.
  one_problem <- write_tiny_data(ghost = FALSE)
  writeLines(
    c("date,opponent,dl_match_id,kickoff,pitch", "07/01/2026,Rovers,1,20:00,Pitch 1"),
    file.path(one_problem, "fixtures.csv")
  )
  build_site_data(one_problem, out)
  text <- paste(readLines(file.path(out, "src", "generated", "meta.json")), collapse = "\n")
  expect_match(text, '"problems": ["fixtures dated on a match already recorded', fixed = TRUE)
})

test_that("a run on another day is byte-identical", {
  # Two runs on one day cannot catch a date stamp between them, whatever its format.
  # So the clock is moved, in a process of its own because this rebinds base R's.
  out <- withr::local_tempdir()
  runner <- withr::local_tempfile(fileext = ".R")
  writeLines(c(
    "moved <- list(",
    "  Sys.time = function() as.POSIXct('2031-06-15 12:00:00', tz = 'UTC'),",
    "  Sys.Date = function() as.Date('2031-06-15'),",
    "  date = function() 'Sun Jun 15 12:00:00 2031'",
    ")",
    "for (name in names(moved)) {",
    "  unlockBinding(name, baseenv())",
    "  assign(name, moved[[name]], envir = baseenv())",
    "}",
    "stopifnot(format(Sys.Date()) == '2031-06-15')",
    "source('scripts/build-site-data.R', local = TRUE)",
    paste0("build_site_data('data', ", deparse(out), ")")
  ), runner)

  result <- run_rscript(shQuote(runner), here::here())

  expect_equal(result$status, 0L, info = result$text)
  expect_identical(snapshot_folder(out), snapshot_folder(file.path(run_one, "site")))
})

# Rows that stop the export ----

# Adds the row each kind of stop needs to crafted data that has nothing wrong with it.
STOPPING_ROWS <- list(
  list(
    prefix = "matches recorded more than once",
    file = "matches.csv", row = "07/01/2026,,1,1,",
    named = "matches recorded more than once: 07/01/2026. Fix data/matches.csv."
  ),
  list(
    prefix = "attendance recorded twice for the same player and date",
    file = "attendance.csv", row = "07/01/2026,Ann",
    named = paste(
      "attendance recorded twice for the same player and date: Ann 07/01/2026.",
      "Fix data/attendance.csv."
    )
  )
)

add_row_to <- function(data_dir, file, row) {
  cat(paste0(row, "\n"), file = file.path(data_dir, file), append = TRUE)
}

# The folder around crafted data made into a project, so that the real command can
# run in it. Without .Rprofile or renv/: a child reading those in a copy would have
# renv install itself under ~/.local/share/renv.
make_project_around <- function(data_dir) {
  root <- dirname(data_dir)
  file.copy(here::here("R"), root, recursive = TRUE)
  dir.create(file.path(root, "scripts"))
  file.copy(here::here("scripts", "build-site-data.R"), file.path(root, "scripts"))
  file.copy(here::here("borulanta.Rproj"), root)
  root
}

# Rscript scripts/build-site-data.R, the script's own main guard included.
run_export_command <- function(root) run_rscript("scripts/build-site-data.R", root)

test_that("each stopping prefix still starts what validate_app_data() says", {
  # The failure that matters most here. If R/data.R rewords one of these, the problem
  # goes back to the banner, nothing stops, and fees publish wrongly without a sound.
  expect_setequal(names(STOPPING_PROBLEMS), map_chr(STOPPING_ROWS, "prefix"))

  for (kind in STOPPING_ROWS) {
    data_dir <- write_two_season_data()
    add_row_to(data_dir, kind$file, kind$row)
    problems <- withr::with_dir(dirname(data_dir), suppressWarnings(load_app_data()))$problems

    expect_true(any(startsWith(problems, paste0(kind$prefix, ": "))), label = kind$prefix)
    # Each one names the file it would tell you to fix, and that file exists.
    expect_true(file.exists(file.path(dirname(data_dir), STOPPING_PROBLEMS[[kind$prefix]])))
  }
})

test_that("the real command exits 0 on clean data, so a non-zero exit below means something", {
  root <- make_project_around(write_two_season_data())
  expect_false(any(file.exists(file.path(root, c(".Rprofile", "renv")))))

  result <- run_export_command(root)

  expect_equal(result$status, 0L, info = result$text)
  expect_true(file.exists(file.path(root, "site", "src", "generated", "meta.json")))
})

test_that("each repeated row stops the real command, names the row and writes nothing", {
  for (kind in STOPPING_ROWS) {
    data_dir <- write_two_season_data()
    root <- make_project_around(data_dir)
    site <- file.path(root, "site")

    # A populated folder, with a file a finished run would have deleted as stale.
    build_site_data(data_dir, site)
    writeLines("{}", file.path(site, "public", "data", "seasons", "s99.json"))
    before <- snapshot_folder(site)

    add_row_to(data_dir, kind$file, kind$row)
    result <- run_export_command(root)

    # R's own status for an error, which a timeout's 124 is not.
    expect_equal(result$status, 1L, info = result$text)
    expect_match(result$text, kind$named, fixed = TRUE)
    expect_match(result$text, "Nothing was written.", fixed = TRUE)
    expect_identical(snapshot_folder(site), before)
  }
})

test_that("both kinds at once are both named, every row of each", {
  data_dir <- write_two_season_data()
  add_row_to(data_dir, "matches.csv", "07/01/2026,,1,1,")
  add_row_to(data_dir, "matches.csv", "14/01/2026,,1,1,")
  add_row_to(data_dir, "attendance.csv", "21/01/2026,Ann")
  out <- withr::local_tempdir()

  error <- tryCatch(build_site_data(data_dir, out), error = conditionMessage)

  # In the match table's order, which is newest first.
  expect_match(error, "more than once: 14/01/2026, 07/01/2026. Fix data/matches.csv.", fixed = TRUE)
  expect_match(error, "and date: Ann 21/01/2026. Fix data/attendance.csv.", fixed = TRUE)
  expect_length(list.files(out, recursive = TRUE), 0)
})

test_that("only a problem that starts with a prefix stops the export", {
  expect_silent(stop_on_wrong_fees(character()))
  expect_silent(stop_on_wrong_fees(c(
    "attendance for an unknown player: Ghost",
    # The wording alone in the middle of another problem is not that problem.
    "payments from an unknown player: matches recorded more than once: Ghost"
  )))
  expect_error(
    stop_on_wrong_fees("matches recorded more than once: 07/01/2026"),
    "Nothing was written"
  )
})

test_that("every other problem validate_app_data() can list goes in the banner", {
  data_dir <- write_two_season_data()
  add <- function(name, ...) {
    cat(paste0(c(...), "\n"), file = file.path(data_dir, name), sep = "", append = TRUE)
  }
  add("matches.csv", "01/01/2020,,1,1,")
  add("attendance.csv", "01/01/2020,Ann", "15/01/2026,Ann", "21/01/2026,Ghost")
  add("payments.csv", "01/01/2020,Ann,5", "08/01/2026,Ghost,5")
  add("player_seasons.csv", "s1,Nobody,FALSE,TRUE", "s9,Ann,TRUE,TRUE")
  add(
    "match_events.csv",
    "15/01/2026,,us,10,goal,Ann", "21/01/2026,1,us,10,goal,Ghost", "28/01/2026,2,them,10,goal,Them"
  )
  writeLines(
    c("date,opponent,dl_match_id,kickoff,pitch", "07/01/2026,Rovers,1,20:00,Pitch 1"),
    file.path(data_dir, "fixtures.csv")
  )
  writeLines(c(
    "position,team,played,won,drawn,lost,goals_for,goals_against,goal_difference,points,scraped_on",
    "1,Rovers,1,1,0,0,2,0,2,3,01/03/2026"
  ), file.path(data_dir, "league_table.csv"))
  writeLines(c(
    "date,home_team,away_team,home_goals,away_goals,dl_match_id",
    "07/01/2026,Rovers,City,2,0,9", "07/01/2026,Rovers,City,2,0,9"
  ), file.path(data_dir, "league_results.csv"))
  writeLines(
    c("date,minute,player,reason", "21/01/2026,30,Ann,A guest who scored no goal on file"),
    file.path(data_dir, "uncredited_goals.csv")
  )
  out <- withr::local_tempdir()

  expect_no_error(suppressWarnings(build_site_data(data_dir, out)))

  problems <- as.character(unlist(read_from(out, "src", "generated", "meta.json")$problems))
  for (kind in c(
    "matches dated before the first season",
    "attendance dated before the first season",
    "payments dated before the first season",
    "attendance for a date with no match",
    "attendance for an unknown player",
    "payments from an unknown player",
    "roster entries for an unknown player",
    "roster entries for an unknown season",
    "match events for a date with no match",
    "match events for an unknown player",
    "match events for a team other than ours",
    "goal events that do not add up to the scoreline",
    "goals in data/uncredited_goals.csv that match no goal event, or more than one",
    "fixtures dated on a match already recorded",
    "missing from data/league_table.csv",
    "league results recorded more than once",
    "players in attendance but not on that season's roster"
  )) {
    expect_true(any(startsWith(problems, kind)), label = kind)
  }
  expect_setequal(problems, suppressWarnings(load_export_data(data_dir))$problems)
  for (prefix in names(STOPPING_PROBLEMS)) {
    expect_false(any(startsWith(problems, prefix)), label = prefix)
  }
})

test_that("a warning that is not a data problem still surfaces", {
  data_dir <- write_tiny_data()
  cat("21/01/2026,,x,1,\n", file = file.path(data_dir, "matches.csv"), append = TRUE)
  expect_warning(load_export_data(data_dir), "parsing issues")
})

test_that("load_export_data refuses a folder archived_charges() could not read from", {
  expect_error(load_export_data(file.path(tempdir(), "elsewhere")), "called data")
})

test_that("a fresh checkout with nothing played and no snapshots still exports", {
  data_dir <- write_tiny_data(with_matches = FALSE)
  out <- withr::local_tempdir()
  # season_span() warns on a match table with no rows at all, then answers correctly.
  suppressWarnings(build_site_data(data_dir, out))
  read <- function(name) {
    jsonlite::fromJSON(
      file.path(out, "src", "generated", paste0(name, ".json")), simplifyVector = FALSE
    )
  }

  expect_length(read("matches"), 0)
  expect_length(read("banners")$fixtures, 0)

  fixtures <- read("fixtures")
  expect_false(fixtures$have_fixtures)
  expect_length(fixtures$fixtures, 0)
  expect_null(fixtures$scraped_on)

  league <- read("league")
  expect_length(league$rows, 0)
  expect_null(league$scraped_on)

  meta <- read("meta")
  expect_length(meta$problems, 0)
  expect_null(meta$freshness$last_result)
  expect_null(meta$freshness$scraped_on)
  expect_null(meta$seasons[[1]]$first_match)

  # Ann paid without having been charged, so she is in credit.
  fees <- read("fees")
  expect_equal(fees$balances[[1]]$player, "Ann")
  expect_equal(fees$balances[[1]]$balance, -10)
  expect_equal(fees$balances[[1]]$balance_display, "-\u00a310.00")
  expect_equal(fees$totals$credit, 10)
})

test_that("each match page is the summary of that night's match", {
  rows <- read_generated("matches")
  played <- app_data$matches |> filter(!is.na(season_id))

  expect_equal(strings_of(rows, "date"), format(sort(played$date, decreasing = TRUE), "%Y-%m-%d"))

  for (row in rows) {
    summary <- match_summary(
      played |> filter(date == as.Date(row$date)), app_data$attendance, app_data$events
    )
    expect_setequal(names(row), c(
      "season_id", "date", "result", "points", "opponent", "season_label", "squad_size",
      "scorers", "man_of_the_match"
    ))

    expect_equal(row$season_id, summary$match$season_id)
    expect_equal(row$result, summary$match$result)
    expect_equal(row$points, summary$match$points)
    if (is.na(summary$match$opponent)) {
      expect_null(row$opponent)
    } else {
      expect_equal(row$opponent, summary$match$opponent)
    }
    expect_equal(
      row$season_label,
      app_data$seasons$label[match(summary$match$season_id, app_data$seasons$season_id)]
    )
    expect_equal(row$squad_size, summary$squad_size)
    expect_equal(row$squad_size, n_distinct(
      app_data$attendance$player[app_data$attendance$date == as.Date(row$date)]
    ))

    # Each can be missing, and the site leaves out what is.
    expect_rows(row$scorers, summary$scorers, paste(row$date, "scorers"))
    if (is.na(summary$mom)) {
      expect_null(row$man_of_the_match)
    } else {
      expect_equal(row$man_of_the_match, summary$mom)
    }
  }
})

# The page drops what a match does not have, so the site has to be told what is
# missing: a week with no man of the match, or no goals on file, is an ordinary week.
test_that("a match page drops what its match does not have", {
  last_date <- max(app_data$matches$date)

  for (types in list("mom", "goal", c("goal", "mom"))) {
    data <- app_data
    data$events <- data$events |> filter(!(date == last_date & event_type %in% types))
    newest <- round_trip(export_match_pages(data))[[1]]
    summary <- match_summary(
      data$matches |> filter(date == last_date), data$attendance, data$events
    )

    expect_setequal(names(newest), c(
      "season_id", "date", "result", "points", "opponent", "season_label", "squad_size",
      "scorers", "man_of_the_match"
    ))
    expect_equal(newest$date, format(last_date, "%Y-%m-%d"))
    expect_equal(newest$result, summary$match$result)
    expect_equal(newest$squad_size, summary$squad_size)
    expect_rows(newest$scorers, summary$scorers, paste(types, collapse = " "))
    expect_equal(newest$man_of_the_match, if (!is.na(summary$mom)) summary$mom)
    if ("mom" %in% types) expect_null(newest$man_of_the_match)
    if ("goal" %in% types) expect_length(newest$scorers, 0)
  }
})

test_that("every match page's lineup has its entry in that match's own season file", {
  for (row in read_generated("matches")) {
    season_file <- read_subset(row$season_id)
    expect_true(row$date %in% strings_of(season_file$match_details, "date"))
  }
})

test_that("a match dated before the first season stays out of the match pages", {
  data <- app_data
  early <- data$matches |> slice(1) |> mutate(date = as.Date("2001-01-03"), season_id = NA_character_)
  data$matches <- bind_rows(data$matches, early)

  rows <- export_match_pages(data)
  expect_false("2001-01-03" %in% map_chr(rows, "date"))
  expect_equal(length(rows), sum(!is.na(app_data$matches$season_id)))
})

test_that("a synced match with no attendance yet has its page, with nobody in the lineup", {
  data <- app_data
  newest <- max(data$matches$date)
  data$attendance <- data$attendance |> filter(date != newest)

  rows <- round_trip(export_match_pages(data))
  expect_equal(rows[[1]]$date, format(newest, "%Y-%m-%d"))
  expect_equal(rows[[1]]$squad_size, 0L)

  scope <- scope_to_seasons(data, rows[[1]]$season_id)
  details <- round_trip(export_match_details(
    season_form_data(scope$attendance, scope$matches), scope$attendance
  ))
  expect_equal(details[[1]]$date, rows[[1]]$date)
  expect_length(details[[1]]$lineup, 0)
})

test_that("a match page with no opponent or events has none of them", {
  data_dir <- write_tiny_data()
  out <- withr::local_tempdir()
  build_site_data(data_dir, out)
  last <- jsonlite::fromJSON(
    file.path(out, "src", "generated", "matches.json"), simplifyVector = FALSE
  )[[1]]

  expect_equal(last$result, "2-2")
  expect_equal(last$points, 1)
  expect_null(last$opponent)
  expect_length(last$scorers, 0)
  expect_null(last$man_of_the_match)
  expect_equal(last$season_label, "Season 1")
  expect_equal(last$squad_size, 2)
})

# The attendance guard in scripts/publish-site.sh ----

test_that("matches_without_attendance() names matches with no row, oldest first", {
  matches <- tibble(date = as.Date(c("2026-03-04", "2026-01-07", "2026-02-04")))
  attendance <- tibble(date = as.Date("2026-02-04"), player = c("Ann", "Bob"))

  expect_identical(
    matches_without_attendance(matches, attendance),
    as.Date(c("2026-01-07", "2026-03-04"))
  )
  expect_length(matches_without_attendance(matches[3, ], attendance), 0)
  # Attendance with no match is a different problem, and it goes in the banner.
  expect_length(matches_without_attendance(matches[0, ], attendance), 0)
})

test_that("a real match with its attendance taken away is named", {
  newest <- max(app_data$matches$date)
  rest <- app_data$attendance |> filter(date != newest)

  expect_true(newest %in% matches_without_attendance(app_data$matches, rest))
})

# Rscript scripts/build-site-data.R --matches-without-attendance, as the guard runs it.
ask_for_missing_attendance <- function(root) {
  result <- run_rscript(c("scripts/build-site-data.R", "--matches-without-attendance"), root)
  lines <- strsplit(result$text, "\n", fixed = TRUE)[[1]]
  c(result, list(dates = grep("^[0-9]{2}/[0-9]{2}/[0-9]{4}$", lines, value = TRUE)))
}

test_that("the guard's command names the dates and writes nothing, and the export carries on", {
  data_dir <- write_two_season_data()
  root <- make_project_around(data_dir)

  clean <- ask_for_missing_attendance(root)
  expect_equal(clean$status, 0L, info = clean$text)
  expect_length(clean$dates, 0)

  add_row_to(data_dir, "matches.csv", "22/04/2026,,1,1,")
  add_row_to(data_dir, "matches.csv", "15/04/2026,,1,1,")
  missing <- ask_for_missing_attendance(root)
  expect_equal(missing$status, 0L, info = missing$text)
  expect_identical(missing$dates, c("15/04/2026", "22/04/2026"))
  expect_false(file.exists(file.path(root, "site")))

  # Ben's decision: only a repeated match date or attendance row stops the export.
  exported <- run_export_command(root)
  expect_equal(exported$status, 0L, info = exported$text)
  expect_true(file.exists(file.path(root, "site", "src", "generated", "meta.json")))
})

test_that("the guard's command leaves a repeated row for the export to stop on", {
  data_dir <- write_two_season_data()
  root <- make_project_around(data_dir)
  add_row_to(data_dir, "attendance.csv", "07/01/2026,Ann")

  asked <- ask_for_missing_attendance(root)

  expect_equal(asked$status, 0L, info = asked$text)
  expect_length(asked$dates, 0)
})
