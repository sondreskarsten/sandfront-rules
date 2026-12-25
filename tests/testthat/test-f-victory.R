small <- function(scenario, turn = 1) {
  game <- game_new(example_map(), turn = turn, strict = FALSE, logistics = FALSE)
  game$options$scenario <- scenario
  game
}

foot <- function(game, nation, place, name = paste(nation, place)) {
  add_custom_unit(game, name, nation, sandfront:::hexes_of(place)[1], strength_of("m", 6, "Commonwealth"))
}

cell <- function(table, place, side) table[[side]][table$place == place]

test_that("62.8: Tobruk is worth 6 to the Axis and 4 to the Commonwealth, Sidi Barrani 3 and nothing", {
  table <- victory_table("Operation Crusader")
  expect_equal(c(cell(table, "Tobruk", "axis"), cell(table, "Tobruk", "commonwealth")), c(6, 4))
  expect_equal(c(cell(table, "Sollum", "axis"), cell(table, "Sollum", "commonwealth")), c(2, 2))
  expect_equal(c(cell(table, "Sidi Barrani", "axis"), cell(table, "Sidi Barrani", "commonwealth")), c(3, 0))
  expect_equal(c(sum(table$axis), sum(table$commonwealth)), c(19, 15))
  expect_equal(lengths(table$hexes[table$place == "Halfaya Pass, both hexes"]), 2)
})

test_that("63.92: the seven places of the retreat score 1, 3, 5, 2, 3, 1 and 1", {
  table <- victory_table("The Long Retreat")
  expect_equal(table$axis, c(1, 3, 5, 2, 3, 1, 1))
  expect_equal(table$place[c(1, 7)], c("Mersa Matruh", "Marble Arch"))
  expect_true(all(table$commonwealth == 0))
})

test_that("64.73: Tobruk is worth 200 to the Axis and 100 to the Commonwealth", {
  table <- victory_table("Full campaign")
  expect_equal(c(cell(table, "Tobruk", "axis"), cell(table, "Tobruk", "commonwealth")), c(200, 100))
  expect_equal(c(cell(table, "Benghazi", "axis"), cell(table, "Benghazi", "commonwealth")), c(75, 100))
  expect_equal(c(cell(table, "Jalo", "axis"), cell(table, "Jalo", "commonwealth")), c(10, 20))
  expect_equal(victory_table("Short campaign"), table)
  expect_true(all(lengths(table$hexes) > 0))
})

test_that("60.82: the Italian Campaign has a table and the short scenarios none", {
  expect_gt(nrow(victory_table("The Italian Campaign")), 0)
  expect_true(all(victory_table("The Italian Campaign")$case == "60.82"))
  expect_equal(nrow(victory_table("Graziani's Offensive")), 0)
  expect_equal(nrow(victory_table("The Last Chance")), 0)
})

test_that("62.8: a difference of 1 to 5 is tactical, 6 to 9 decisive, 10 or more strategic", {
  expect_equal(crusader_level(c(0, 1, 5, 6, 9, 10, -7)), c("draw", "tactical", "tactical", "decisive", "decisive", "strategic", "decisive"))
})

test_that("63.92: 10 points are strategic, 4 to 9 substantive, 1 to 3 marginal", {
  expect_equal(retreat_level(c(0, 1, 3, 4, 9, 10)), c("victory", "marginal", "marginal", "substantive", "substantive", "strategic"))
})

test_that("64.76: the ratio of the totals gives the level", {
  expect_equal(campaign_level(100, 100), "draw")
  expect_equal(campaign_level(150, 100), "marginal")
  expect_equal(campaign_level(100, 250), "decisive")
  expect_equal(campaign_level(251, 100), "smashing")
  expect_equal(campaign_level(10, 0), "smashing")
})

test_that("64.74: 35 Crusader I points of which 18 are used give 17 points", {
  expect_equal(replacement_victory_points(35, 18, "Crusader I", "commonwealth"), 17)
  expect_equal(replacement_victory_points(c(35, 10, 8), c(18, 0, 0), c("Crusader I", "medium trucks", "infantry"), "commonwealth"), 17)
  expect_equal(replacement_victory_points(8, 3, "infantry", "axis"), 5)
  expect_equal(replacement_victory_points(8, 3, "planes", "axis"), 0)
})

test_that("64.75: a withdrawn battalion earns half a point a week up to three, a return costs two", {
  expect_equal(withdrawal_victory_points(4), 2)
  expect_equal(withdrawal_victory_points(c(4, 10)), 5)
  expect_equal(withdrawal_victory_points(10, returns = 1), 1)
  expect_true(may_withdraw_again(turn = 60, returned_turn = 36))
  expect_false(may_withdraw_again(turn = 59, returned_turn = 36))
})

test_that("60.82: a place is held by a combat unit, not by a headquarters", {
  game <- small("The Italian Campaign") |> foot("Italian", "Tobruk")
  expect_true(holds(game, "Tobruk", "axis"))
  expect_false(holds(game, "Tobruk", "commonwealth"))
  expect_false(holds(game, "Bardia", "axis"))
  staff <- small("The Italian Campaign") |>
    add_custom_unit("HQ", "Italian", sandfront:::hexes_of("Tobruk")[1], category = "headquarters")
  expect_false(holds(staff, "Tobruk", "axis"))
  expect_false(holds(game, "Atlantis", "axis"))
})

test_that("62.8: both hexes of Halfaya Pass must be held", {
  pass <- sandfront:::hexes_of("Halfaya Pass, both hexes")
  game <- small("Operation Crusader", 57) |>
    add_custom_unit("One", "German", pass[1], strength_of("m", 6, "Commonwealth"))
  expect_true(holds(game, "Halfaya Pass, both hexes", "axis"))
  expect_false(holds(game, "Halfaya Pass, both hexes", "axis", all_hexes = TRUE))
  score <- victory_points(game)
  expect_false(score$held[score$place == "Halfaya Pass, both hexes" & score$side == "axis"])
  both <- add_custom_unit(game, "Two", "German", pass[2], strength_of("m", 6, "Commonwealth"))
  score <- victory_points(both)
  expect_true(score$held[score$place == "Halfaya Pass, both hexes" & score$side == "axis"])
})

test_that("60.81: Tobruk gives the Commonwealth a strategic victory and Alexandria the Italians", {
  game <- small("Graziani's Offensive")
  expect_equal(victory(game)$level, "none")
  expect_true(is.na(victory(game)$winner))
  british <- foot(game, "Commonwealth", "Tobruk")
  expect_equal(victory(british)[c("case", "winner", "level")], list(case = "60.81", winner = "commonwealth", level = "strategic"))
  italian <- foot(british, "Italian", "Alexandria")
  expect_equal(victory(italian)$winner, "axis")
  expect_equal(victory(italian, in_supply = c(Alexandria = FALSE))$winner, "commonwealth")
})

test_that("60.81: the decisive and tactical levels need every named place", {
  game <- small("Graziani's Offensive") |> foot("Italian", "Mersa Matruh")
  expect_equal(victory(game)$level, "none")
  expect_equal(victory(foot(game, "Italian", "Siwa"))[c("winner", "level")], list(winner = "axis", level = "decisive"))
  tactical <- small("Graziani's Offensive") |>
    foot("Italian", "Sidi Barrani") |> foot("Italian", "Sollum") |> foot("Italian", "Fort Maddalena") |> foot("Italian", "Giarabub")
  expect_equal(victory(tactical)[c("winner", "level")], list(winner = "axis", level = "tactical"))
  expect_equal(victory(tactical, in_supply = c(Giarabub = FALSE))$level, "none")
  british <- small("Graziani's Offensive") |>
    foot("Commonwealth", "Sollum") |> foot("Commonwealth", "Halfaya Pass") |> foot("Commonwealth", "Siwa")
  expect_equal(victory(british)[c("winner", "level")], list(winner = "commonwealth", level = "tactical"))
  wide <- british |> foot("Commonwealth", "Bardia") |> foot("Commonwealth", "Fort Maddalena") |> foot("Commonwealth", "Sidi Omar")
  expect_equal(victory(wide)$level, "decisive")
})

test_that("60.82: most points win, and no Italian supply line is a strategic Commonwealth victory", {
  table <- victory_table("The Italian Campaign")
  game <- small("The Italian Campaign") |> foot("Italian", table$place[1])
  result <- victory(game)
  expect_equal(result$points[["axis"]], table$axis[1])
  expect_equal(result[c("case", "winner", "level")], list(case = "60.82", winner = "axis", level = "victory"))
  expect_equal(victory(game, axis_supply_line = FALSE)[c("winner", "level")], list(winner = "commonwealth", level = "strategic"))
  expect_equal(victory(small("The Italian Campaign"))[c("winner", "level")], list(winner = "commonwealth", level = "strategic"))
  expect_equal(victory(small("The Italian Campaign") |> foot("Italian", "C2002"))$level, "draw")
  unsupplied <- stats::setNames(FALSE, table$place[1])
  expect_equal(victory(game, in_supply = unsupplied)$points[["axis"]], 0)
})

test_that("61.8: who holds Tobruk wins, Bardia makes it decisive", {
  game <- small("The Race for Tobruk", 38)
  expect_equal(victory(game)[c("winner", "level")], list(winner = "commonwealth", level = "victory"))
  british <- foot(game, "Commonwealth", "Tobruk")
  expect_equal(victory(british)[c("winner", "level")], list(winner = "commonwealth", level = "victory"))
  expect_equal(victory(british |> foot("Commonwealth", "Bardia") |> foot("Commonwealth", "Benghazi"))$level, "smashing")
  axis <- foot(game, "German", "Tobruk")
  expect_equal(victory(axis |> foot("German", "Bardia"))[c("winner", "level")], list(winner = "axis", level = "decisive"))
  wide <- axis |> foot("German", "Bardia") |> foot("German", "Benghazi") |> foot("German", "Sidi Barrani") |> foot("German", "Mersa Matruh")
  expect_equal(victory(wide)$level, "strategic")
  expect_equal(victory(axis |> foot("German", "Bardia") |> foot("German", "Benghazi") |> foot("German", "Sidi Barrani"))$level, "decisive")
})

test_that("61.8: Tobruk alone follows the ruling on point F70", {
  axis <- small("The Race for Tobruk", 38) |> foot("German", "Tobruk")
  expect_equal(victory(axis)$winner, "axis")
  other <- axis
  other$rulings <- utils::modifyList(as.list(other$rulings), list(F70 = "B"))
  expect_equal(victory(other)$winner, "commonwealth")
})

test_that("62.8: the difference of the points names the level", {
  game <- small("Operation Crusader", 57) |> foot("German", "Tobruk") |> foot("Commonwealth", "Bardia")
  result <- victory(game)
  expect_equal(unname(result$points), c(6, 3))
  expect_equal(result[c("winner", "level")], list(winner = "axis", level = "tactical"))
  more <- game |> foot("German", "Sidi Barrani")
  expect_equal(victory(more)$level, "decisive")
  expect_equal(victory(small("Operation Crusader", 57))$level, "draw")
})

test_that("62.8: with logistics a holder needs four game-turns of stores and three shots", {
  game <- small("Operation Crusader", 57) |> foot("German", "Tobruk")
  game$options$logistics <- TRUE
  expect_equal(victory(game)$points[["axis"]], 0)
  stocked <- add_dump(game, sandfront:::hexes_of("Tobruk")[1], "axis", ammunition = 500, fuel = 500, stores = 500, water = 500)
  expect_equal(victory(stocked)$points[["axis"]], 6)
})

test_that("63.91: a brigade in Alexandria is a strategic victory, else TOE points on maps E and D are compared", {
  game <- small("The Last Chance", 102)
  expect_equal(victory(game)$level, "draw")
  city <- sandfront:::hexes_of("Alexandria")[1]
  one <- add_custom_unit(game, "Bn", "German", city, strength_of("m", 6, "Commonwealth"))
  expect_equal(victory(one)[c("winner", "level")], list(winner = "axis", level = "tactical"))
  expect_equal(victory(one)$points[["axis"]], 6)
  two <- add_custom_unit(one, "Bn 2", "German", city, strength_of("m", 6, "Commonwealth"))
  expect_equal(victory(two)[c("winner", "level")], list(winner = "axis", level = "strategic"))
  british <- one |>
    add_custom_unit("Line", "Commonwealth", "D3714", strength_of("m", 8, "Commonwealth")) |>
    add_custom_unit("Layforce A Bn", "Commonwealth", "D3714", strength_of("m", 8, "Commonwealth")) |>
    add_custom_unit("Rear", "Commonwealth", "E1829", strength_of("m", 8, "Commonwealth"))
  result <- victory(british)
  expect_equal(unname(result$points), c(6, 8))
  expect_equal(result$winner, "commonwealth")
})

test_that("63.92: the Axis scores the places it still holds", {
  game <- small("The Long Retreat", 110)
  expect_equal(victory(game)[c("winner", "level")], list(winner = "commonwealth", level = "victory"))
  held <- game |> foot("German", "Tobruk")
  expect_equal(victory(held)[c("winner", "level")], list(winner = "axis", level = "substantive"))
  expect_equal(victory(held |> foot("German", "Benghazi") |> foot("German", "Derna"))$level, "strategic")
  expect_equal(victory(game |> foot("German", "El Agheila"))$level, "marginal")
})

test_that("64.71: holding every hex of Alexandria and Cairo for a full game-turn wins outright", {
  game <- small("Full campaign", 40)
  cities <- c(sandfront:::hexes_of("Alexandria"), sandfront:::hexes_of("Cairo"))
  for (hex in cities) game <- add_custom_unit(game, paste("Bn", hex), "German", hex, strength_of("m", 6, "Commonwealth"))
  once <- track_capitals(game)
  expect_equal(tail(once$log$case, 1), "64.71")
  expect_false(victory(once)$level == "outright")
  twice <- track_capitals(once)
  expect_equal(victory(twice)[c("winner", "level")], list(winner = "axis", level = "outright"))
  lost <- twice
  lost$units$active[1] <- FALSE
  lost <- track_capitals(lost)
  expect_false(victory(lost)$level == "outright")
})

test_that("64.72: from game-turn 35 the Commonwealth wins if no Axis unit has a supply line", {
  game <- small("Full campaign", 35) |> foot("German", "Tobruk")
  expect_equal(victory(game, axis_supply_line = FALSE)[c("winner", "level")], list(winner = "commonwealth", level = "automatic"))
  early <- small("Full campaign", 34) |> foot("German", "Tobruk")
  expect_equal(victory(early, axis_supply_line = FALSE)$winner, "axis")
})

test_that("64.73, 64.74, 64.75: occupation, replacement and withdrawal points are added and compared", {
  game <- small("Full campaign", 111) |> foot("German", "Tobruk") |> foot("Commonwealth", "Benghazi")
  result <- victory(game, unused_replacements = c(axis = 0, commonwealth = 0))
  expect_equal(unname(result$points), c(200, 100))
  expect_equal(result[c("winner", "level")], list(winner = "axis", level = "decisive"))
  evened <- victory(game, unused_replacements = c(axis = 0, commonwealth = 17), withdrawal_points = 33)
  expect_equal(unname(evened$points), c(200, 150))
  expect_equal(evened$level, "marginal")
  expect_equal(victory(game, unused_replacements = c(axis = 0, commonwealth = 60), withdrawal_points = 40)$level, "draw")
})

test_that("64.72: a supply line is traced by truck to a dump", {
  game <- game_new(example_map(), strict = FALSE) |>
    add_custom_unit("Foot", "Italian", "C2002", strength_of("m", 6, "Commonwealth"))
  expect_false(supply_line(game, "C2002", "axis"))
  near <- add_dump(game, "C2004", "axis", stores = 10)
  expect_true(supply_line(near, "C2002", "axis"))
  expect_false(supply_line(near, "C2002", "axis", max_mp = 0.5))
  expect_true(supply_line(add_dump(game, "C2002", "axis", stores = 10), "C2002", "axis"))
  expect_false(supply_line(near, "C2002", "commonwealth"))
})
