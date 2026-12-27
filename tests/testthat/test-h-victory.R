end_state <- function(scenario, turn = 1) {
  game <- game_new(example_map(), turn = turn, strict = FALSE, logistics = FALSE)
  game$options$scenario <- scenario
  game
}

at <- function(game, nation, hex, name = paste(nation, hex), toe = 6) {
  add_custom_unit(game, name, nation, hex, strength_of("m", toe, "Commonwealth"))
}

hold <- function(game, nation, ...) {
  for (place in c(...)) game <- at(game, nation, sandfront:::hexes_of(place)[1], paste(nation, place))
  game
}

none <- c(axis = 0, commonwealth = 0)
outcome <- function(game, ...) victory(game, ...)[c("winner", "level")]

test_that("60.81: the Halfaya Pass of the Commonwealth tactical victory is hex C3922", {
  game <- end_state("Graziani's Offensive", 6) |> hold("Commonwealth", "Sollum", "Siwa")
  expect_equal(outcome(game), list(winner = NA_character_, level = "none"))
  expect_equal(outcome(at(game, "Commonwealth", "C3922")), list(winner = "commonwealth", level = "tactical"))
  expect_equal(outcome(at(game, "Commonwealth", "C3821")), list(winner = NA_character_, level = "none"))
  expect_equal(victory(at(game, "Commonwealth", "C3922"), in_supply = c(`Halfaya Pass` = FALSE))$level, "none")
})

test_that("60.81: one hex of Cairo is an Italian strategic victory, Sidi Barrani alone is none", {
  game <- end_state("Graziani's Offensive", 6)
  expect_equal(outcome(at(game, "Italian", "E1931")), list(winner = "axis", level = "strategic"))
  expect_equal(outcome(hold(game, "Italian", "Sidi Barrani")), list(winner = NA_character_, level = "none"))
})

test_that("60.82: Tobruk is 50 to the Italians, Derna 30 to the Commonwealth, and Mersa Brega nothing to the Italians", {
  game <- end_state("The Italian Campaign", 20)
  first <- victory(game |> hold("Italian", "Tobruk") |> hold("Commonwealth", "Derna"))
  expect_equal(first$points, c(axis = 50, commonwealth = 30))
  expect_equal(first$winner, "axis")
  second <- victory(game |> hold("Italian", "Mersa Brega A2021") |> hold("Commonwealth", "Giarabub"))
  expect_equal(second$points, c(axis = 0, commonwealth = 10))
  expect_equal(second$winner, "commonwealth")
})

test_that("61.8: Benghazi, Tobruk, Bardia and two villages in Egypt are strategic; an oasis or a bir is no village", {
  game <- end_state("The Race for Tobruk", 38) |> hold("German", "Tobruk", "Bardia", "Sollum", "Siwa", "Benghazi")
  expect_equal(outcome(game), list(winner = "axis", level = "decisive"))
  expect_equal(outcome(hold(game, "German", "Bir Scheferzen")), list(winner = "axis", level = "decisive"))
  expect_equal(outcome(hold(game, "German", "Sidi Barrani")), list(winner = "axis", level = "strategic"))
  british <- end_state("The Race for Tobruk", 38) |> hold("Commonwealth", "Tobruk", "Bardia") |> hold("German", "Benghazi")
  expect_equal(outcome(british), list(winner = "commonwealth", level = "victory"))
})

test_that("62.8: 11 to 2 is a decisive Axis victory, 19 to 0 strategic and 4 to 4 a draw", {
  game <- end_state("Operation Crusader", 65)
  nine <- victory(game |> hold("German", "Tobruk", "Bardia", "Sidi Barrani") |> hold("Commonwealth", "Sollum"))
  expect_equal(nine$points, c(axis = 11, commonwealth = 2))
  expect_equal(nine[c("winner", "level")], list(winner = "axis", level = "decisive"))
  all_held <- game |>
    hold("German", "Tobruk", "Bardia", "Sollum", "Fort Maddalena", "Sidi Barrani", "Giarabub", "Siwa", "Fort Capuzzo") |>
    at("German", "C3922") |>
    at("German", "C3821")
  expect_equal(victory(all_held)$points, c(axis = 19, commonwealth = 0))
  expect_equal(victory(all_held)$level, "strategic")
  even <- victory(game |> hold("Commonwealth", "Tobruk", "Sidi Barrani") |> hold("German", "Bardia", "Sollum"))
  expect_equal(even$points, c(axis = 4, commonwealth = 4))
  expect_equal(even[c("winner", "level")], list(winner = NA_character_, level = "draw"))
})

test_that("63.91: only Axis strength on map E and Commonwealth strength on map D are compared, without the SAS", {
  game <- end_state("The Last Chance", 102)
  mixed <- game |>
    at("German", "E2005", toe = 10) |>
    at("German", "D2010", toe = 20) |>
    at("Commonwealth", "D3714", toe = 9) |>
    at("Commonwealth", "E1829", toe = 30)
  expect_equal(victory(mixed)$points, c(axis = 10, commonwealth = 9))
  expect_equal(outcome(mixed), list(winner = "axis", level = "tactical"))
  raiders <- game |>
    at("German", "E2005", toe = 6) |>
    at("Commonwealth", "D3714", toe = 5) |>
    at("Commonwealth", "D3715", "L Det SAS", toe = 20)
  expect_equal(victory(raiders)$points, c(axis = 6, commonwealth = 5))
  two <- game |> at("German", "E3714", "One") |> at("German", "E3714", "Two") |> at("Commonwealth", "D3714", toe = 40)
  expect_equal(outcome(two), list(winner = "axis", level = "strategic"))
})

test_that("63.92: 3 points are marginal, 4 substantive, 10 strategic, and the Commonwealth wins when the Axis holds nothing", {
  game <- end_state("The Long Retreat", 110)
  expect_equal(victory(hold(game, "German", "Mersa Matruh", "El Agheila", "Marble Arch"))[c("winner", "level", "points")],
               list(winner = "axis", level = "marginal", points = c(axis = 3)))
  expect_equal(victory(hold(game, "German", "Bardia", "Marble Arch"))$level, "substantive")
  expect_equal(victory(hold(game, "German", "Tobruk", "Bardia", "Derna"))[c("level", "points")], list(level = "strategic", points = c(axis = 10)))
  expect_equal(victory(hold(game, "Commonwealth", "Tobruk"))$winner, "commonwealth")
})

test_that("64.73, 64.76: the campaigns share one table and the ratio of the totals names the level", {
  for (name in c("Full campaign", "Short campaign")) {
    game <- end_state(name, 111)
    even <- victory(game |> hold("German", "Mersa Matruh") |> hold("Commonwealth", "Tobruk"), unused_replacements = none)
    expect_equal(even$points, c(axis = 100, commonwealth = 100))
    expect_equal(even[c("winner", "level")], list(winner = NA_character_, level = "draw"))
    close <- victory(game |> hold("German", "Tobruk", "Jalo") |> hold("Commonwealth", "Benghazi", "Derna"), unused_replacements = none)
    expect_equal(close$points, c(axis = 210, commonwealth = 150))
    expect_equal(close[c("winner", "level")], list(winner = "axis", level = "marginal"))
    edge <- game |> hold("German", "Mersa Matruh") |> hold("Commonwealth", "Benghazi", "Derna")
    expect_equal(outcome(edge, unused_replacements = none), list(winner = "commonwealth", level = "marginal"))
    expect_equal(outcome(hold(edge, "Commonwealth", "Tobruk"), unused_replacements = none), list(winner = "commonwealth", level = "decisive"))
    expect_equal(outcome(game |> hold("German", "Tobruk", "Bardia") |> hold("Commonwealth", "Benghazi"), unused_replacements = none), list(winner = "axis", level = "smashing"))
  }
})

test_that("64.73, 64.74: with no listed place held the unused replacement points alone decide", {
  game <- end_state("Short campaign", 111) |> at("German", "A1519") |> at("Commonwealth", "C4407")
  expect_equal(victory(game, unused_replacements = none)$points, c(axis = 0, commonwealth = 0))
  expect_equal(victory(game, unused_replacements = none)$level, "draw")
  counted <- victory(game, unused_replacements = c(axis = 300, commonwealth = 200))
  expect_equal(counted$points, c(axis = 300, commonwealth = 200))
  expect_equal(counted[c("winner", "level")], list(winner = "axis", level = "marginal"))
})

test_that("62.8: a combat unit of any strength scores a place, elsewhere it needs a strength point", {
  crusader <- end_state("Operation Crusader") |> at("German", "C4807", toe = 0.5)
  expect_equal(victory(crusader)$points[["axis"]], 6)
  campaign <- end_state("The Italian Campaign") |> at("German", "C4807", toe = 0.5)
  expect_equal(victory(campaign)$points[["axis"]], 0)
})

test_that("64.72: with no Axis unit left on the map the Commonwealth wins the campaign at once", {
  game <- end_state("Full campaign", 40)
  expect_equal(outcome(at(game, "Commonwealth", "C4807")), list(winner = "commonwealth", level = "automatic"))
  expect_false(victory(at(game, "German", "C4807"))$level == "automatic")
  expect_false(victory(at(end_state("Full campaign", 20), "Commonwealth", "C4807"))$level == "automatic")
})

test_that("64.72: in the logistics game an Axis unit needs a dump within 60 truck movement points", {
  game <- game_new(example_map(), turn = 40, strict = FALSE, logistics = TRUE)
  game$options$scenario <- "Full campaign"
  game <- at(game, "German", "C2002")
  expect_equal(victory(game)$level, "automatic")
  expect_false(victory(add_dump(game, "C2004", "axis", stores = 5))$level == "automatic")
  expect_false(victory(game, axis_supply_line = TRUE)$level == "automatic")
})
