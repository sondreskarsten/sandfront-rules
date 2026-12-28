library(dplyr)
library(purrr)
library(tidyr)
library(tibble)
library(stringr)
library(jsonlite)

json_dir <- "data-raw/json"
read_raw <- function(file, dir = json_dir) fromJSON(file.path(dir, file), simplifyVector = FALSE)
`%||%` <- rlang::`%||%`

value_of <- function(x) {
  if (is.null(x)) return(NA_real_)
  if (is.list(x)) return(suppressWarnings(as.numeric(x$value)))
  if (identical(x, "0+")) return(0)
  if (is.character(x)) return(as.numeric(str_extract(x, "^\\d+")))
  as.numeric(x)
}
paren_of <- function(x) is.list(x)
flag_of <- function(x) isTRUE(x)

rating_names <- c("barrage", "vulnerability", "anti_armor", "armor_protection",
                  "close_assault_attack", "close_assault_defense", "anti_air")

rating_row <- function(x) {
  values <- map(set_names(rating_names), \(r) value_of(x[[r]]))
  parens <- map(set_names(rating_names, paste0(rating_names, "_paren")), \(r) paren_of(x[[r]]))
  as_tibble(c(values, parens))
}

rule_files <- list.files(json_dir, "^rules_.*json$")
rule_sources <- map(rule_files, read_raw)

rules <- map(rule_sources, \(src) {
  headings <- src$headings
  map(src$rules, \(r) tibble(
    id = r$id,
    title = r$title %||% headings[[r$id]] %||% NA_character_,
    text = r$text %||% NA_character_,
    params = list(r$params),
    refs = list(as.character(unlist(r$refs))),
    flags = list(as.character(unlist(r$flags))),
    erratum = r$erratum %||% NA_character_
  )) |> list_rbind()
}) |>
  list_rbind() |>
  mutate(section = as.integer(str_extract(id, "^\\d+")), .after = id) |>
  arrange(section)

errata <- read_raw("errata_1979.json")$errata |>
  map(\(e) tibble(id = e$id, kind = e$kind %||% NA_character_, effect = e$effect %||% NA_character_,
                  text = e$text, params = list(e$params))) |>
  list_rbind()

addenda <- read_raw("rulebook_addenda.json")$rules |>
  map(\(e) tibble(id = e$id, kind = e$kind %||% NA_character_, text = e$text, params = list(e$params))) |>
  list_rbind()

rulings_options <- source("data-raw/rulings.R")$value

flag_text <- c(map(rule_sources, "flags"),
               map(c("tables_01.json", "units.json", "unit_types.json", "weapons.json", "aircraft.json",
                     "reinforcements.json", "rulebook_addenda.json"), \(f) read_raw(f)$flags)) |>
  list_flatten() |>
  unlist()
flag_text <- flag_text[!duplicated(names(flag_text))]
flag_text[["F59"]] <- "48.0 lets the patrol phase take place only if there was no combat in the operations stage. 5.2 and 33.0 say the same of assaults by the phasing player, and 16.21 of his anti-armor fire and close assaults. The case 16.21 is followed in every game; the wording of 48.0 is reading B."
flag_text <- c(flag_text,
  F108 = "39.35 tells the player to subtract the aborting fighter's maneuver from the enemy fighter's and allows the abort at -10 or better. Read that way an inferior fighter may always abort. The package subtracts the other way round.",
  F101 = "4.1 as recorded has hexrow 01xx cover hexrow 39xx of the previous section. The printed distances of chart 37.42 fit only if column xx01 covers column xx34, which the package uses. Needs confirmation.",
  F102 = "8.33 and 8.42 let vehicles cross an escarpment only downwards and by track, while note 6 of chart 8.37 has a road cancel hexside costs. Needs a decision for roads that cross an escarpment.",
  F103 = "Chart 8.37 shifts close assault against a level 2 fortification three columns. The worked example in 15.35 counts two. The package uses the chart. Needs confirmation.",
  F106 = "32.21 doubles ammunition for the phasing side, which gives 2 for an assault. Chart 50.2 gives 1 for a phasing assault. Needs a decision.",
  F163 = "29.56 gives roads the cost of tracks in a rainstorm, but chart 8.37 has no cost for a track through swamp, which is entered only by road or railroad. The package takes the cost of a track through clear terrain.",
  F202 = "49.14 to 49.16 let a unit run on fuel in its own tanks, and the set-up lists name only dumps and trucks. Nothing says whether the tanks are full at the start of a scenario.",
  F201 = "The scenarios and chart 34.86 name five planes that the aircraft chart has no line for: Hurricane IIE, Wellington II, Wellington V, Baltimore II and Baltimore III, and one Wellington without a model. The package gives them the ratings of the nearest charted model of the same plane.",
  F200 = "Rommel arrives at 20/2 as 'Rommel (DAK)', and the only sheet line with that counter is the Deutsches Afrika Korps HQ, so the package has one unit named Rommel. The set-ups of Operation Crusader and the Alamein scenarios do not name him; he starts with any German unit there.",
  F203 = "No sentence says what becomes of the first line trucks and the cargo of a unit that is eliminated in combat. A parent unit in the hex takes them, as trucks belong to the largest parent (8.96); without one the package lets them leave play.",
  F107 = "Gun and flak ratings are printed on the ship counters, and the package takes them from there. The example in 30.23 lets the Ajax fire into the next hex, which 30.21 allows heavy cruisers of 4 points; its counter shows a light cruiser with 3 and 6.",
  F204 = "14.32 shifts anti-armor fire for the terrain of the defending armor and does not say whether the fire of the non-phasing player at the assaulting armor is shifted for the hexside as well. The package shifts it for the hex of that armor only.",
  F205 = "8.42 bars every vehicle from climbing an escarpment and 21.23 gives every vehicle of a formation breakdown points. Nothing says what a step costs a formation whose men go on foot beside vehicles, when the two pay different costs.",
  F206 = "54.43 lets the Axis run its trains in the convoy stage and gives their load for an operations stage. The game-turn has a naval convoy stage, and each operations stage a truck convoy movement phase; the case does not say which it means. The package runs them in the naval convoy stage, the only one that the print calls a convoy stage.",
  F207 = "54.41 gives a rail hex to the side whose land combat unit last went through it. No scenario that begins after the Axis reached the railway says which hexes it holds. The package counts the hexes where its combat units stand or have passed since play began.",
  F208 = "63.31 lets artillery with 18-pounders or 18/25-pounders take 25-pounders. In the set-up the 18-pounders belong to two anti-tank regiments and no artillery unit has any. The case does not say whether it means the guns or the units.",
  F209 = "49.17 lets a unit take fuel from abandoned or broken down enemy vehicles, whose owner says how much they hold. No case says how much fuel stays in the tanks of a vehicle that breaks down. The package counts the fuel that broken down trucks carried as cargo.",
  F210 = "8.53a lists squadron ground support units not stacked with friendly combat units among those that may never react. 35.12 says that one without a friendly combat unit may react when an enemy combat unit moves next to it, and is eliminated if it cannot. The package follows 35.12, which would otherwise say nothing.",
  F212 = "The 1979 errata let a coastal ship move four Tripoli and Tunisia boxes in an operations stage (56.31) but do not say what is left for the sea hexes of map A. The package counts 12.5 of the 50 points for a box and lets the last box end off Nofilia, as chart 8.89 does.",
  F213 = "The addendum to 30.36 eliminates a commando unit aboard a sunk warship, but no case says when the unit goes aboard. The package lets it board in Alexandria as the ship is assigned, so that the enemy can sink both before the landing.",
  F214 = "22.31 names the Tripoli box as a major repair facility and 21.63 tows a marker 10 points in a repair phase. No case says how a towed marker moves in the boxes off the map. The package tows it from hex A2802 as chart 8.89 moves a unit with an allowance under 15.",
  F215 = "63.45 gives the Axis seven real dumps for two lines of supplies and lets no dump hold more than 33% of the total of each type. With four dumps on map D the other three can hold only 99% of the other line. The package reads 33% as a third, rounded up.",
  F216 = "The keys of charts 4.46 to 4.49 stop a rating in parentheses only while a unit in the hex has ammunition and the rating without parentheses. The erratum to 3.4, 15.17 and the erratum to 23.11 name no ammunition.",
  F219 = "Chart 24.17 bars a fake supply dump when the fake dumps in play are, or would exceed, half of the real supply dumps in play. It does not say whether the dumps of one side or of both are meant.",
  F218 = "62.33 lists the off-map air facilities of the Commonwealth in Operation Crusader one by one: Port Said, Kabrit, and Abu Seier and Fayid for one squadron each. It does not say what becomes of Ismailia, Deversoir and Ethiopia of chart 36.53.",
  F211 = "20.85 lets a similar unit go in place of one below 75%. The schedule brings most withdrawn units back by name; the print does not say what comes back when another one left. The package brings back the unit that left.",
  F105 = "35.23 gives Commonwealth squadrons 18 ready and 6 reserve planes from July 1941, its chart from 1942. The errata prefers the chart for the first capacity and does not mention the date. Needs a decision.",
  F109 = "48.0 has no sentence that lets player B repeat the phases of player A; 5.2 and 33.0 have one. The package repeats reserve designation to patrol for player B in every variant.",
  F110 = "56.32 moves Axis coastal ships in the truck convoy phase only. The outlines have both players carry cargo between African ports in a tactical shipping segment of the organization phase (33.0, 48.0) or plan it in a phase of the naval convoy stage (5.2). The package follows 56.32; no function acts in the step tactical shipping, and the step is in every stage of the land game too.",
  F111 = "52.11 and 52.13 speak of villages and birs; chart 52.7 heads its columns town and bir. Village is read as town.",
  F112 = "Villages and birs draw different amounts of water (chart 52.7) and share one map symbol. The print does not say which hex is which. Needs a ruling; until the map data names the places, wells exist almost nowhere on the printed map.",
  F113 = "A barrage pins only the battalion fired at (erratum 12.44). Section 13 does not say what its parent and sister units may do: 8.56 has a detachment for reaction, retreat before assault has none.",
  F114 = "46.27 against the procedure of 46.0: flak at full strength against every target group, or TOE points allocated group by group with ammunition for each attack. The print was read again and does not settle it. Needs a ruling.",
  F115 = "46.0 adjusts the flak column for all enemy planes other than fighters in the hex, by chart 46.4. The erratum withdraws that chart for the note under 46.3, which counts the planes of the target group.",
  F116 = "38.35 adds to the refit die by the nation of the planes, the note stored with chart 38.37 by the nation of the ground unit. They differ for captured planes and for Italian squadrons with German planes.",
  F117 = "30.41 allows a chariot raid from July 1941 and 30.42 has it planned two weeks ahead. The print does not say whether the date is that of the attempt or of the planning.",
  F118 = "15.84#5 makes forward guns lose vulnerability points equal to at least half of the raw points lost and does not say whether these are part of the loss or added to it.",
  F119 = "15.84 charges all guns but anti-aircraft guns; the printed example of section 15 takes nothing from the forward anti-tank regiment of the Commonwealth.",
  F120 = "12.17 makes non-phasing forward guns liable to close assault losses even when they take no part. Nothing says the same, or the opposite, of forward guns of the phasing player.",
  F121 = "3.34 lets a headquarters with guns of its own live on as a non-combat headquarters when the guns are lost; 19.63 knows eliminated headquarters. Nothing says which holds for a headquarters that loses an infantry point of its own.",
  F122 = "51.22 takes 2% of the TOE points of units in a hex that lack stores, rounded to the nearest point, and does not say whether each unit or the hex is rounded. Nine battalions of 6 lose nothing for each unit and one point for the hex.",
  F123 = "The sequence outlines have both players set the position of all gun and armor class units; 12.1 gives a position to artillery only.",
  F124 = "17.1 takes the morale of the assigned parent away from a battalion attached elsewhere and does not name the rating it uses instead.",
  F125 = "26.14 removes a revealed dummy minefield at the end of the movement segment, 26.23 at the end of 'that movement phase'. With continual movement the two differ.",
  F126 = "The footnote of chart 16.6 gives recce a -1 on patrol survival. Whether it covers the light tanks that 16.11 lets patrol is not in the stored text.",
  F127 = "Artillery has built-in transport (3.4) and flak 'like artillery' (46.13). No sentence says so of anti-tank guns, and chart 54.2 gives no towing figure for them; their chart CPA is used.",
  F128 = "The outlines give three lead times for Commonwealth production: two turns (5.2), one month (33.0), two months (48.0). See F25 for 20.21 against 20.72.",
  F129 = "5.2 plans replacement arrivals in the naval convoy schedule phase, 33.0 and 48.0 in the naval convoy arrival phase.",
  F130 = "The erratum to 11.32 turns the '+' in the third line of the formula into a multiplication sign. Read literally that multiplies by 10 where 11.33 to 11.35 divide by 10.",
  F131 = "30.36 keeps a ship below 50% in port until repaired to above 50%; a ship that never fell below may sail at exactly 50%.",
  F132 = "28.15 charges one stores point for every five prisoner points and does not say what one to four points cost.",
  F133 = "49.3 takes 6% of 'all fuel on the map, not in convoys at sea'. Boxes off the map and loaded coastal ships are neither.",
  F134 = "52.22 lets the Commonwealth treat working railway hexes as pipelines and bars the Axis from using the defunct Barce-Benghazi railway. Whether that line waters the Commonwealth is not said.",
  F135 = "The stored text of 8.7 has no rule against passing other loads on the single line.",
  F136 = "31.0 sends Rommel to Germany on a roll of 12 and brings him back the next game-turn. It does not say where the counter returns.",
  F137 = "No case lists the planes that fly without a pilot; the rule is in the layout and the key of the aircraft characteristics charts (chart 4.44).",
  F138 = "The size mark III (regiment) is listed in 4.22 and has no level of its own in the stacking rules.",
  F139 = "A line of the Italian formation organization chart (19.32) gives an anti-tank unit without its size.",
  F140 = "Some headquarters have an offensive close assault rating of 0 without parentheses beside a parenthesized defensive rating.",
  F141 = "Three cases call the truck convoy movement phase a segment.",
  F142 = "No sentence says whether the headquarters itself needs trucks when its formation is motorized.",
  F143 = "10.31 has every enemy hex that exerts a zone of control on friendly combat units attacked 'by artillery barrage or by close assault'. 10.33 to 10.35 accept a barrage only with the holding off points of 10.34 and otherwise demand a close assault.",
  F144 = "10.36 sends back a unit able neither to assault nor to hold off. Nothing says what happens to a unit that could have attacked a hex it had to attack (10.31) and did not.",
  F145 = "18.24 gives a unit released from Reserve II a disorganization point if it 'voluntarily' makes a close assault, anti-armor fire or barrage. Whether fire in answer to the enemy is voluntary is not said.",
  F146 = "26.26 shifts one column for the defender when the attackers are in an enemy minefield 'or against an enemy in one'. Chart 8.37 gives the shift in the row friendly minefield, none in the row enemy minefield, and has note 13 for an assaulting force in an enemy minefield.",
  F147 = "30.42 has a chariot raid take place in the seventh stage after its planning and 30.45 allows one attempt in the game. Nothing says what becomes of a raid that is planned and not made.",
  F148 = "30.16 asks two stages in port for each stage in action, 30.25 two stages in Alexandria after a bombardment. Whether the second is part of the first is not said.",
  F149 = "44.22 gives the Axis planes based in Italy and Sicily that are otherwise out of the game (the Malta availability levels). No sentence names the base they fly from.",
  F150 = "45.66 rolls for the pilot of a fighter shot down. How the plane that flak destroys is picked among the planes of a group, some with rated pilots, is not said.",
  F151 = "The erratum to 12.44 keeps a pin on the battalion fired at. Whether the rest of its formation may fire and assault follows from it and is recorded here beside F113.",
  F152 = "The note of chart 54.2 gives light trucks 'off-road' an extra breakdown point for each hex and hexside. Whether a track is off-road is not said.",
  F153 = "41.91 keeps a unit pinned from the air in an enemy zone of control 'if in an enemy zone of control when pinned'. A unit that comes into a zone after the pin is not covered by the words.",
  F154 = "50.0 lets a TOE point carry without trucks 'only enough ammunition to fire once'. The cost of one fire differs with the kind of fire and the sentence names none.",
  F155 = "20.43 trains gun replacement points for one stage 'by the training rules for reinforcements'; 17.35 asks for an infantry or tank instruction battalion and names none for guns.",
  F156 = "20.74 splits the replacement points of a game-turn evenly over its stages by the total of all types. Who decides which types come in which stage is not said in so many words.",
  F157 = "60.34 sets up Dump 1 with 1500 stores in any hex of map C in Libya away from the enemy. Chart 54.12 allows 1000 stores in a dump outside a village or major city.",
  F158 = "The set-up of the scenarios of 60.0 puts the 4th CCNN Division in hex C4507, which the map data reads as mountain with a stacking limit of 3. The division is over the limit where it starts. Either the terrain as read from the scan or the set-up is wrong.",
  F159 = "The outline of the land game (5.2) prints no convoy resolution phase and no supply distribution segment; 33.0 and 48.0 print both. sequence_steps gives both steps to every game.",
  F160 = "The printed set-up of scenario group 60.0 fills some hexes over their stacking limit. 9.14 tests stacking when a movement segment ends; 9.31 and 9.32 speak of units that move. Read as: a set-up stack stands until a unit stops in it or its points grow.",
  F161 = "17.33 says training is interrupted when the unit spends capability points and names no loss beyond the stage. Read as: that stage does not count.",
  F162 = "35.14 charges the upkeep of ground support units per operations stage and names no step. Read as: once, at the air maintenance of the stage, not at the strategic maintenance.",
  F104 = "14.35 sends a shift below column 1 to column 0. The note to chart 14.6 keeps column 0 for attacks with 1 to 4 raw points before terrain. The package uses 14.35. Needs confirmation.")

stopifnot(!anyDuplicated(names(flag_text)), !anyDuplicated(rulings_options$flag), all(rulings_options$flag %in% names(flag_text)))

open_points <- tibble(flag = names(flag_text), note = unname(flag_text)) |>
  mutate(number = as.integer(str_remove(flag, "F"))) |>
  arrange(number) |>
  select(-number) |>
  left_join(rulings_options, by = "flag")

charts <- read_raw("tables_01.json")$tables
charts <- set_names(charts, map_chr(charts, "id"))
aircraft_chart <- read_raw("aircraft.json")
charts[["4.44"]] <- list(
  id = "4.44",
  image = paste(sort(unique(map_chr(aircraft_chart$aircraft, "image"))), collapse = ", "),
  title = "Aircraft characteristics (the values are in `aircraft`)",
  key = aircraft_chart$key,
  note = aircraft_chart$note,
  notes = aircraft_chart$notes
)

range_ends <- function(label) {
  label <- as.character(label)
  if (str_detect(label, "^<=")) return(c(-Inf, as.numeric(str_remove(label, "<="))))
  if (str_detect(label, "^>=")) return(c(as.numeric(str_remove_all(label, ">=|\\+")), Inf))
  if (str_detect(label, "\\.\\.")) return(as.numeric(str_remove(str_split_1(label, "\\.\\."), "\\+")))
  if (str_detect(label, "^-\\d+-$")) return(c(-Inf, as.numeric(str_remove(label, "-$"))))
  if (str_detect(label, "^\\d+\\+$")) return(c(as.numeric(str_remove(label, "\\+")), Inf))
  if (str_detect(label, "^\\d+-\\d+$")) return(as.numeric(str_split_1(label, "-")))
  rep(as.numeric(str_remove_all(label, "[+*]")), 2)
}

range_rows <- function(ranges) {
  str_split_1(ranges, ",") |>
    map(\(r) set_names(range_ends(str_trim(r)), c("low", "high")) |> as.list() |> as_tibble()) |>
    list_rbind()
}

columns_tbl <- function(chart, labels) {
  ends <- map(labels, range_ends)
  tibble(chart = chart, column = seq_along(labels), label = as.character(labels),
         from = map_dbl(ends, 1), to = map_dbl(ends, 2))
}

result_rows <- function(chart, part, column, results) {
  imap(compact(results), \(ranges, result) {
    range_rows(ranges) |> mutate(chart = chart, part = part, column = column, result = result, .before = 1)
  }) |> list_rbind()
}

by_position <- function(chart, part, results) {
  imap(results, \(cells, result) {
    imap(cells, \(ranges, column) {
      if (is.null(ranges)) return(NULL)
      range_rows(ranges) |> mutate(chart = chart, part = part, column = column, result = result, .before = 1)
    }) |> list_rbind()
  }) |> list_rbind()
}

labels_15 <- unlist(charts[["15.79"]]$columns)
labels_12 <- names(charts[["12.6"]]$results$infantry)
labels_17 <- names(charts[["17.4"]]$results)
labels_21 <- names(charts[["21.38"]]$results_percent)

chart_columns <- bind_rows(
  columns_tbl("12.6", labels_12),
  columns_tbl("14.6", 0:16) |> mutate(to = if_else(column == 17L, Inf, to)),
  columns_tbl("15.79", labels_15),
  columns_tbl("17.4", labels_17),
  columns_tbl("21.38", labels_21),
  columns_tbl("40.4", unlist(charts[["40.4"]]$distance_hexes)),
  columns_tbl("40.8", unlist(charts[["40.8"]]$columns)),
  columns_tbl("41.5", unlist(charts[["41.5"]]$columns)),
  columns_tbl("41.5 torpedo", unlist(charts[["41.5"]]$torpedo_points_columns)),
  columns_tbl("41.5 barrage", unlist(compact(charts[["41.5"]]$barrage_points_columns))),
  columns_tbl("41.52", unlist(charts[["41.52"]]$average_bombload_of_six_planes)),
  columns_tbl("45.4", unlist(charts[["45.4"]]$maneuver_difference)),
  columns_tbl("45.5", unlist(charts[["45.5"]]$difference)),
  columns_tbl("46.3", unlist(charts[["46.3"]]$columns))
)

fifteen <- function(side, part, table) {
  imap(table, \(results, label) {
    if (is.list(results)) result_rows("15.79", paste(side, part), match(label, labels_15), results)
    else result_rows("15.79", paste(side, part), match(label, labels_15), list(yes = results))
  }) |> list_rbind()
}

a15 <- charts[["15.79"]]$attacker
d15 <- charts[["15.79"]]$defender
retreats <- c("1" = "retreat_1_hex", "2" = "retreat_2_hexes", "3" = "retreat_3_hexes")

results <- bind_rows(
  imap(charts[["12.6"]]$results, \(cols, class) {
    imap(cols, \(res, label) result_rows("12.6", class, match(label, labels_12), res)) |> list_rbind()
  }) |> list_rbind(),
  fifteen("attacker", "loss", a15$loss_percent),
  fifteen("attacker", "captured", a15$captured),
  fifteen("attacker", "engaged", a15$engaged),
  fifteen("defender", "loss", d15$loss_percent),
  fifteen("defender", "captured", d15$captured),
  imap(retreats, \(key, hexes) {
    imap(d15[[key]], \(r, label) result_rows("15.79", "defender retreat", match(label, labels_15), set_names(list(r), hexes))) |>
      list_rbind()
  }) |> list_rbind(),
  imap(charts[["17.4"]]$results, \(res, label) result_rows("17.4", "morale", match(label, labels_17), res)) |> list_rbind(),
  imap(charts[["21.38"]]$results_percent, \(res, label) result_rows("21.38", "breakdown", match(label, labels_21), res)) |> list_rbind(),
  imap(charts[["29.61"]]$results, \(res, season) result_rows("29.61", season, 1L, res)) |> list_rbind(),
  by_position("40.8", "strafing", charts[["40.8"]]$results),
  imap(charts[["41.5"]]$targets, \(res, target) by_position("41.5", target, res)) |> list_rbind(),
  by_position("46.3", "other destroyed", charts[["46.3"]]$other_missions$destroyed),
  by_position("46.3", "other aborted", charts[["46.3"]]$other_missions$aborted),
  by_position("46.3", "fighter destroyed", charts[["46.3"]]$fighter_missions$destroyed)
) |>
  mutate(result = str_remove(result, "%$")) |>
  mutate(low = if_else(chart == "15.79" & part == "defender loss" & column == 12 & result == "10", 34, low)) |>
  arrange(chart, part, column, low)

anti_armor_damage <- imap(charts[["14.6"]]$rows, \(cells, rolls) {
  ends <- range_ends(rolls)
  tibble(row = match(rolls, names(charts[["14.6"]]$rows)), low = ends[1], high = ends[2],
         column = seq_along(cells), damage = unlist(cells))
}) |> list_rbind()

chart_results <- bind_rows(
  results,
  anti_armor_damage |> transmute(chart = "14.6", part = "damage", column, result = as.character(damage), low, high)
)

terrain <- charts[["8.37"]]$rows |>
  map(\(r) tibble(
    terrain = r$terrain,
    cp_non_motorized = as.character(r$cp_non_motorized %||% NA),
    cp_motorized = as.character(r$cp_motorized %||% NA),
    breakdown = as.character(r$breakdown %||% NA),
    barrage = as.character(r$barrage %||% NA),
    anti_armor = as.character(r$anti_armor %||% NA),
    close_assault = as.character(r$close_assault %||% NA),
    stacking = as.numeric(r$stacking %||% NA)
  )) |>
  list_rbind() |>
  mutate(kind = case_when(
    terrain %in% c("clear", "gravel", "salt marsh", "heavy vegetation", "rough", "mountain", "delta", "desert", "major city", "swamp") ~ "hex",
    terrain %in% c("ridge", "up slope", "down slope", "up escarpment", "down escarpment", "wadi", "major river", "minor river") ~ "hexside",
    terrain %in% c("road", "track", "railroad") ~ "route",
    .default = "feature"
  ), .after = terrain)

shift_value <- function(x) {
  case_when(str_detect(x, "^L") ~ -parse_number_chr(x), str_detect(x, "^R") ~ parse_number_chr(x), x == "0" ~ 0, .default = NA)
}
parse_number_chr <- function(x) as.numeric(str_extract(x, "\\d+(\\.\\d+)?"))
terrain <- terrain |>
  mutate(across(c(barrage, anti_armor, close_assault), shift_value, .names = "{.col}_shift")) |>
  mutate(across(c(cp_non_motorized, cp_motorized, breakdown), parse_number_chr, .names = "{.col}_value"))

weapons <- read_raw("weapons.json")$weapons |>
  map(\(w) bind_cols(
    tibble(weapon = w$name, nation = w$nation, class = w$class, cpa = value_of(w$cpa), cpa_plus = identical(w$cpa, "0+")),
    rating_row(w),
    tibble(fuel_rate = value_of(w$fuel_rate), bar = value_of(w$breakdown_adjustment),
           us_tank = flag_of(w$us_tank), airdroppable = flag_of(w$airdroppable),
           anti_armor_before_turn_63 = value_of(w$anti_armor_before_turn_63))
  )) |>
  list_rbind()

unit_types <- read_raw("unit_types.json")$unit_types |>
  map(\(u) bind_cols(
    tibble(nation = u$nation, id_code = u$id_code, type = u$type, cpa = value_of(u$cpa)),
    rating_row(u),
    tibble(max_toe = if (identical(u$max_toe, "9+3")) 12 else value_of(u$max_toe), max_toe_paren = paren_of(u$max_toe),
           max_toe_us_tanks = value_of(u$max_toe_us_tanks_only),
           assignable = list(map(u$assignable_toe, \(a) tibble(class = a$class, max = value_of(a$max))) |> list_rbind()),
           historically_motorized = flag_of(u$historically_motorized), keeps_cpa = flag_of(u$keeps_cpa),
           bar = value_of(u$breakdown_adjustment), vehicle = u$vehicle %||% NA_character_,
           armor_only_when_trucked = flag_of(u$armor_protection_only_when_trucked),
           at_augmentation_from_turn_75 = flag_of(u$anti_tank_augmentation_from_turn_75),
           upgrade_from_turn = if (flag_of(u$upgrade_from_turn_39)) 39 else if (flag_of(u$upgrade_from_turn_87)) 87 else NA_real_,
           hq_at_augmentation = flag_of(u$hq_anti_tank_augmentation))
  )) |>
  list_rbind()

# Errata sheet 1979, 4.43 to 4.45: the corrections that the raw files hold beside the printed values.
corrected_unit <- function(u) {
  fix <- u$errata_1979
  if (!is.null(fix$assigned_to)) u$parent <- paste(fix$assigned_to, "HQ")
  if (!is.null(fix$arrives)) u$arrives <- fix$arrives
  u
}
corrected_plane <- function(a) {
  for (field in intersect(names(a$erratum), c("range", "fuel"))) a$configurations[[1]][[field]] <- a$erratum[[field]]
  if (!is.null(a$erratum$remove_mission)) a$configurations[[1]]$missions[[a$erratum$remove_mission]] <- NULL
  a
}

nation_group <- function(x) case_when(str_detect(x, "Ital") ~ "Italian", str_detect(x, "German") ~ "German", .default = "Commonwealth")

unit_sheets <- read_raw("units.json")$sheets
unit_symbols <- read_raw("unit_symbols.json")$units |> map(as_tibble) |> list_rbind()
order_of_battle <- map(unit_sheets, \(s) {
  map(s$units, \(u) {
    u <- corrected_unit(u)
    if ("20th Australian Inf Bde HQ" %in% c(u$name, u$parent)) u$arrival_morale <- 0
    arr <- u$arrives
    tibble(
      sheet = s$sheet, sheet_nation = s$nation, name = u$name, parent = u$parent %||% NA_character_,
      counter = u$counter %||% NA_character_, id_code = u$id_code %||% NA_character_,
      strength = u$toe$strength %||% NA_character_, toe = value_of(u$toe$toe), toe_paren = paren_of(u$toe$toe),
      weapons = list(map(u$toe$weapons, \(w) tibble(count = value_of(w$count), weapon = w$weapon %||% NA_character_, unit_type = w$unit_type %||% NA_character_)) |> list_rbind()),
      deployed = identical(arr, "D") || identical(arr, "deployed"),
      arrives_turn = if (is.list(arr)) value_of(arr$turn) else NA_real_,
      arrives_stage = if (is.list(arr)) value_of(arr$stage) else NA_real_,
      stacking_points = value_of(u$stacking_points), stacking_paren = flag_of(u$stacking_parenthesized),
      basic_morale = suppressWarnings(as.numeric(u$basic_morale %||% s$basic_morale)),
      arrival_morale = suppressWarnings(as.numeric(u$arrival_morale %||% s$arrival_morale %||% NA)),
      engineering = !is.null(u$engineering) && !identical(u$engineering, FALSE) || any(grepl("capabilities of an engineer battalion", unlist(u$note))),
      heading_only = flag_of(u$heading_only), details_on_other_sheet = !is.null(u$details_on_other_sheet) && !identical(u$details_on_other_sheet, FALSE),
      note = paste(unlist(u$note) %||% NA_character_, collapse = " ")
    )
  }) |> list_rbind()
}) |>
  list_rbind() |>
  mutate(unit_id = row_number(), nation = nation_group(sheet_nation), side = if_else(nation == "Commonwealth", "commonwealth", "axis"), .before = 1) |>
  mutate(note = na_if(note, "NA")) |>
  left_join(unit_symbols, by = c("sheet", "name")) |>
  # The ID code column is empty on this sheet. Its units have the tank symbol, and every other Italian light and medium
  # tank battalion has the code k or l.
  mutate(id_code = if_else(sheet == "Unassigned Armored Units" & is.na(id_code), if_else(str_detect(name, "\\(L\\)"), "k", "l"), id_code))

aircraft <- read_raw("aircraft.json")$aircraft |>
  map(corrected_plane) |>
  map(\(a) imap(a$configurations, \(k, i) tibble(
    plane = a$name, nation = a$nation, class = a$class, configuration = i,
    range = value_of(k$range), tacair = value_of(k$tacair), may_initiate = flag_of(k$may_initiate_air_combat),
    maneuver = value_of(k$maneuver),
    bombload = value_of(k$bombload), fuel = value_of(k$fuel),
    cap = as.character(k$missions$cap_or_strafe %||% NA), scramble = as.character(k$missions$scramble %||% NA),
    bomb = as.character(k$missions$bomb %||% k$missions$strafe_or_bomb %||% NA),
    strafe = as.character(k$missions$cap_or_strafe %||% k$missions$strafe_or_bomb %||% NA),
    strafe_and_bomb = !is.null(k$missions$strafe_or_bomb),
    reconnaissance = as.character(k$missions$reconnaissance %||% NA),
    drop_tanks = flag_of(k$drop_tanks), torpedo = value_of(k$torpedo), transport_toe = value_of(k$transport$toe_points), transport_tons = value_of(k$transport$supply_tons)
  )) |> list_rbind()) |>
  list_rbind()

unit_line <- function(units) map(units, \(u) tibble(unit = u$unit %||% NA_character_, detail = paste(unlist(u$detail) %||% NA_character_, collapse = "; "))) |> list_rbind()
rein <- read_raw("reinforcements.json")
reinforcements <- bind_rows(
  map(c(rein$commonwealth, rein$errata_1979), \(r) tibble(side = "commonwealth", nation = "Commonwealth", turn = r$turn, stage = r$stage %||% NA, action = r$action %||% "arrive",
                                    units = list(unit_line(r$units)), trucks = list(r$trucks), transport = list(r$transport_required), note = r$note %||% NA_character_)) |> list_rbind(),
  map(rein$axis, \(r) tibble(side = "axis", nation = r$nation %||% NA_character_, turn = r$turn, stage = r$stage %||% NA, action = r$action %||% "arrive",
                             units = list(unit_line(r$units)), trucks = list(r$trucks), transport = list(r$transport_required), note = r$note %||% NA_character_)) |> list_rbind()
) |> arrange(turn, stage)

# 20.81: the units of a formation that the schedule withdraws or returns, by the parents of the unit sheets.
members_of <- function(names, whole = rep(TRUE, length(names))) {
  found <- order_of_battle$unit_id[match(names, order_of_battle$name)]
  stopifnot(!anyNA(found))
  below <- order_of_battle$name[match(names[whole], order_of_battle$name)]
  while (length(below) > 0) {
    under <- order_of_battle |> filter(.data$parent %in% .env$below, .data$nation == "Commonwealth", !.data$unit_id %in% .env$found)
    found <- c(found, under$unit_id)
    below <- under$name
  }
  found
}
formation_moves <- read_raw("formation_moves.json")$moves |>
  map(\(m) {
    names <- map_chr(m$units, "name")
    less <- unlist(m$less)
    line <- filter(reinforcements, .data$side == "commonwealth", .data$turn == m$turn, .data$stage == m$stage, .data$action == m$action)[m$line %||% 1, ]
    stopifnot(nrow(line$units[[1]]) == length(names) + !is.null(m$any_infantry))
    trucks <- line$transport[[1]]
    listed <- compact(line$trucks)[1][[1]]
    tibble(action = m$action, turn = m$turn, stage = m$stage, name = names,
           unit_ids = map2(names, map_lgl(m$units, \(u) !u$headquarters_only), \(n, whole) setdiff(members_of(n, whole), if (length(less) > 0) members_of(less))),
           truck_points = as.numeric(trucks$truck_value_points %||% NA), motorization_points = as.numeric(trucks$motorization_points %||% NA),
           light = as.numeric(listed$light %||% NA), medium = as.numeric(listed$medium %||% NA), heavy = as.numeric(listed$heavy %||% NA),
           infantry_toe = as.numeric(m$infantry_toe %||% NA), any_infantry = as.numeric(m$any_infantry %||% 0))
  }) |>
  list_rbind()

locations <- read_raw("locations.json")$rows |>
  map(\(r) tibble(place = r[[1]], hex = list(as.character(unlist(r[[2]]))), major_city = flag_of(r[[3]]), port = flag_of(r[[4]]),
                  assigned_garrison = flag_of(r[[5]]), victory_condition = flag_of(r[[6]]))) |>
  list_rbind()

scenarios <- read_raw("scenarios.json")$groups


save_data <- function(...) usethis::use_data(..., overwrite = TRUE, compress = "xz")
source("data-raw/registry.R")

chart_aliases <- bind_rows(chart_aliases, tibble(alias = "38.38", chart = "38.37")) |>
  filter(chart %in% names(charts))

f59 <- "16.21 is followed in every game: the phasing player may patrol in a stage in which he made no anti-armor fire and no close assault. The outlines keep their wording as reading B of the flag (48.0: no combat in the stage). Case text outranks an outline."
resolutions <- resolutions |>
  mutate(resolution = if_else(point == "F59", f59, resolution),
         basis = if_else(point == "F59", "16.21#1, #2; sentence_map 5.2 n67, 33.0 n73, 48.0 n81", basis)) |>
  bind_rows(tibble(
    point = "11.32 erratum", source = "errata", allocation = "genuine conflict in print (misprint)",
    resolution = "The 1979 erratum turns the '+' in the third line of the formula of 11.32 into 'x'. The only '+' that the scan shows on that line is the sign before the 10, so the erratum read literally gives rating times TOE strength times 10. That conflicts with 11.33, 11.34 and the example of 11.35, which divide by 10 and which the errata leave alone. actual_points() keeps the reading that agrees with them: rating times TOE strength, divided by 10 (flag F130, reading A).",
    evidence = "inferred",
    basis = "errata 11.32; 11.33#1, 11.33#4, 11.34#1, 11.35; the sign printed on line 3 may be a division sign that the scan gives as '+'"))
open_points <- open_points |>
  mutate(resolution = if_else(flag == "F59", f59, resolution))

source("data-raw/variants.R")

save_data(rules, errata, addenda, open_points, charts, chart_columns, chart_results, terrain, weapons, unit_types,
          order_of_battle, aircraft, reinforcements, formation_moves, locations, scenarios, sentences, sentence_values, examples,
          rule_references, resolutions, rule_coverage, chart_aliases, sequence_steps, rule_points, rule_readings, rule_sources, rule_holders, rule_versions, version_readings, version_overlays)

usethis::use_data(rules, errata, addenda, open_points, charts, chart_columns, chart_results, terrain, weapons, unit_types,
                  order_of_battle, aircraft, reinforcements, formation_moves, locations, scenarios, sentences, sentence_values, examples,
                  rule_references, resolutions, rule_coverage, chart_aliases, sequence_steps, rule_points, rule_readings, rule_sources, rule_holders, rule_versions, version_readings, version_overlays,
                  internal = TRUE, overwrite = TRUE, compress = "xz")
