#' The rulebook as data
#'
#' The numbered cases, the 1979 errata, the rulebook's own addenda and every
#' printed sentence, all in the package's own words with the original case numbers
#' and values.
#'
#' * `rules`: one row for each of the 1,688 cases, with `id`, `section`, `title`,
#'   `text`, `params` (values the case fixes), `refs`, `flags` and `erratum`.
#' * `errata`: the errata of September 1979, with `id`, `kind`, `effect`, `text`
#'   and `params`.
#' * `addenda`: the addenda printed in the rulebook.
#' * `sentences`: one row for each printed sentence, heading, chart note and
#'   footnote. `sentence_id` is the case and a running number, `kind` tells what the
#'   sentence is, `meaning` what it says, `values` what it fixes, `in_extraction`
#'   whether `rules` carries it, `issue` what differs and `disposition` whether a
#'   function names its case (`cited`, `open`) or why none needs to (`example`,
#'   `reference`, `not a rule`). `cited` says that a function names the case, not that
#'   it carries out the sentence. `tested` is `TRUE` for a sentence that a test names
#'   by its `sentence_id`; the tests written before this column name cases only.
#' * `sentence_values`: the `values` of `sentences`, one row for each key.
#' * `examples`: the printed examples, with the number of `figures` each fixes.
#' * `rule_references`: one row for each reference from one case to another.
#'   `status` compares two readings of the rulebook: `printed` is a reference that
#'   the sentence table records in `values` for a sentence of the case, `used` is
#'   one that `rules$refs` holds for the case. `"used only"` therefore does not
#'   say that the print lacks the reference: the sentence table records
#'   references for a part of its sentences only. `"printed only"` references are
#'   not followed by the package; some of them name a case that does not exist.
#' * `rule_coverage`: the functions that name each case.
#'
#' @format Tibbles.
#' @source The rulebook of 1979 and its errata of September 1979.
#' @family rulebook data
#' @examples
#' rules[rules$id == "15.4", c("id", "text")]
#' dplyr::count(sentences, kind)
"rules"

#' @rdname rules
"errata"

#' @rdname rules
"addenda"

#' @rdname rules
"sentences"

#' @rdname rules
"sentence_values"

#' @rdname rules
"examples"

#' @rdname rules
"rule_references"

#' @rdname rules
"rule_coverage"

#' Points the rulebook leaves unclear
#'
#' `open_points` lists every flagged point: `note` describes it, `question`, `a`,
#' `b` and `c` give the readings where there is a choice, `default` the reading the
#' package follows, `status` how well the documentation supports it and `basis`
#' the passages it rests on. The values of `status`:
#'
#' * `verified`: an erratum, a chart value or the wording of a case settles the
#'   point.
#' * `inferred`: the documentation settles it by its order of authority (errata,
#'   chart values, numbered cases, outlines, chart notes, examples; the specific
#'   passage before the general one).
#' * `ruling needed`: the print was read and is silent or bears both readings.
#'   The default is the literal wording where there is one; where there is none
#'   `default` is `NA`, no reading is preferred and [ruling()] stops until
#'   [set_rulings()] chooses one. A default is never a rule that players made up.
#' * `unverifiable`: the stored text does not settle the point and the passage
#'   could not be read in the print (a chart or drawing that only the page
#'   image shows).
#'
#' Points without a `question` are notes on the data and have no readings.
#' `resolutions` holds every point that was settled when the printed text was
#' compared with the rules data, flagged or not, with the kind of gap
#' (`allocation`) and the `evidence` grade.
#'
#' @format Tibbles.
#' @source Comparison of the printed rulebook, its charts and the errata.
#' @family rulebook data
#' @examples
#' dplyr::count(resolutions, evidence)
"open_points"

#' @rdname open_points
"resolutions"

#' Readings of the open points and who holds them
#'
#' The catalogue behind the labels of [rulings()]. `rule_points` has one row for
#' each open point with a question: its `kind` (`reading` for a choice between
#' readings, `value` where the ruling is a number), `status`, `default`,
#' `basis`, `played_as` (the reading the package plays at a point that has no
#' default, until a ruling is set) and `effect`: `code` where a function reads the point, `none` where
#' the choice changes nothing in a game yet. `rule_readings` has one row for each reading of a point, in the
#' words of this package, with its `standing`:
#'
#' * `print`: an erratum, a chart value or the wording of a case settles it.
#' * `print-inferred`: the order of authority settles it.
#' * `own-fill`: the print settles nothing; the package follows this reading,
#'   the literal wording, so that a game can be played.
#' * `alternative`: the print bears the reading and the package does not follow
#'   it.
#' * `print-open`: a reading at a point that the print leaves open.
#'
#' `rule_sources` lists the editions that readings are taken from, with `url`,
#' `licence`, what of their text may be used (`text_use`) and `authority`:
#' `base` for the print and its errata, `fill` for this package, `variant` for
#' every other source. `rule_holders` has one row for each source and reading:
#' `role` is `decides` where the source follows the reading and `lists` where
#' it names it among others, `locator` says where, and `verdict` how the
#' reading stands to the print (`is-print`, `is-erratum`, `departs`,
#' `print-silent`, `misreading`, `not-compared`). A reading that several
#' sources share has several rows. Only a source of authority `base` or `fill`
#' gives a default. `rule_versions` names the versions of the game, see
#' [versions()], and `version_readings` the readings in which each departs from
#' the print, with the source that decides for the reading. `version_overlays`
#' has the cells of charts, boxes, map and counters in which a version departs
#' from the print: the table, the key of its row, the column, the value of the
#' version and `base_value`, the value of the print that it replaces. A function
#' that reads such a table gets the cells of the version of its game. The same tables are in the folder `variants` of the
#' installed package as text files, for other programs.
#'
#' @format Tibbles.
#' @source `data-raw/variants.R`.
#' @family rulebook data
#' @examples
#' dplyr::count(rule_readings, standing)
#' rule_holders[rule_holders$flag == "F20", ]
#' rulings()[rulings()$flag == "F20", c("flag", "choice", "standing", "held_by", "label")]
"rule_readings"

#' @rdname rule_readings
"rule_points"

#' @rdname rule_readings
"rule_sources"

#' @rdname rule_readings
"rule_holders"

#' @rdname rule_readings
"rule_versions"

#' @rdname rule_readings
"version_readings"

#' @rdname rule_readings
"version_overlays"

#' Charts and tables
#'
#' `charts` holds the 78 charts as printed, by number; chart 4.44 holds the key
#' and notes of the aircraft characteristics charts, whose values are in [aircraft]. `chart_columns` and
#' `chart_results` hold the charts that are read with a value and a roll, in the
#' long form that [chart_column()] and [chart_result()] use. `chart_aliases` gives
#' the other numbers under which the booklets print a chart. `terrain` is chart
#' 8.37. `sequence_steps` is the sequence of play: each step with the games that
#' use it and the printed sequences (5.2, 33.0, 48.0) that hold it.
#'
#' @format `charts` is a named list, the others are tibbles.
#' @source The chart booklets of the game.
#' @family rulebook data
#' @examples
#' names(charts)[1:5]
#' sequence_steps[sequence_steps$game == "air", c("key", "printed")]
"charts"

#' @rdname charts
"chart_columns"

#' @rdname charts
"chart_results"

#' @rdname charts
"chart_aliases"

#' @rdname charts
"terrain"

#' @rdname charts
"sequence_steps"

#' Units, weapons, planes and scenarios
#'
#' `order_of_battle` holds the lines of the unit sheets, with the symbol of the
#' counter in `symbol`, `unit_types` and
#' `weapons` the ratings of unit types and weapon systems, `aircraft` the ratings
#' of the planes, `reinforcements` the reinforcement tracks with their remarks in `note`, `formation_moves` the
#' units of the formations that these withdraw and return, `locations` the
#' named places with their hexes and `scenarios` the set-ups of the scenarios.
#'
#' @format Tibbles; `scenarios` is a list.
#' @source The unit sheets, charts and scenario sections of the game.
#' @family rulebook data
#' @examples
#' order_of_battle[1:3, c("name", "nation", "arrives_turn")]
"order_of_battle"

#' @rdname order_of_battle
"formation_moves"

#' @rdname order_of_battle
"unit_types"

#' @rdname order_of_battle
"weapons"

#' @rdname order_of_battle
"aircraft"

#' @rdname order_of_battle
"reinforcements"

#' @rdname order_of_battle
"locations"

#' @rdname order_of_battle
"scenarios"

#' Log sheets
#'
#' The 13 printed forms on which players keep their records (4.5), as data:
#' `log_sheets` has the forms, `log_sheet_fields` everything printed on them. The
#' cover of the sheets calls the forms suggestions. The state of a game holds
#' the values itself, and [fill_log_sheets()] writes them out as tables. `held_in` names the
#' column of a game (`table$column`) or the function that gives the value, `filled_in` the
#' column of the filled sheets.
#'
#' The truck capacities printed on the form `"trucks"` equal those of chart 54.2
#' and are left out.
#'
#' @format `log_sheets`: one row per form with `form`, `title`, `contents_name` (the
#'   title in the list on the cover), `case`, `user` (the group of 4.52 to 4.55),
#'   `one_per` (what one copy or row stands for) and `doubt`.
#'   `log_sheet_fields`: one row per printed field, column or unit box with `form`,
#'   `part` (0 for the heading), `kind`, `section`, `line` (the row of boxes or the
#'   block a field is in), `group` (a heading over several fields), `field` (the label
#'   as printed), `type`, `symbol` (of a unit box), `rows` (rows to write in), `copies`
#'   (times the column is printed), `lines` (writing lines in a row), `note`,
#'   `held_in` (missing for blank cells, the number of a dump, which has no effect
#'   (4.55), and the requisition form, a message between players of one side),
#'   `filled_in` (missing for the numbers of dump and prisoner markers, which the game
#'   does not hold) and `doubt`. A missing `field` or `symbol` is blank in print. `doubt` says what the
#'   print leaves unclear; `one_per`, `type` and `note` are this package's words.
#' @source The log sheets of the 1979 game, read from scans; `data-raw/log-sheets.R`.
#' @family rulebook data
#' @examples
#' log_sheet_fields[log_sheet_fields$form == "supply_dump", c("field", "rows")]
"log_sheets"

#' @rdname log_sheets
"log_sheet_fields"

#' The printed map
#'
#' Hex terrain, hexside features and routes of map sections A to E. [printed_map()]
#' turns them into a map.
#'
#' Hex fills, slopes, escarpments, ridges and wadis were first read from the scans
#' of the five sheets by colour, then corrected by eye against the terrain key
#' printed on sheet A: every mountain hex, heavy vegetation, swamp, the rivers of
#' sheet E (major, minor, lake hexsides), and every village, bir and oasis symbol.
#' Roads, tracks and railroads, finished and unfinished, were traced by eye hex by
#' hex. Unfinished roads and railroads have `state` `"unbuilt"` (8.47,
#' 24.51) as in September 1940; [scenario_game()] opens what a later scenario
#' finds built. All 36 places of [locations] fall on a land hex and all 13 ports on a
#' hex read as coastal. The whole map was compared with a second, separate reading;
#' all 937 differences were settled by eye on the scans, and every coast hex and the
#' hexsides between coast hexes were measured there.
#'
#' Known limits. The rules name no terrain that governs a hex showing several
#' (14.33 and 15.35 speak of combat only); a hex has the largest terrain other
#' than clear covering at least a quarter of its land, which is this package's
#' choice. `doubt` marks hexes whose corrected reading was uncertain. The key
#' shows only a teal dot for a village or bir; black dots on sheet E are kept in
#' `black_dot` and not treated as villages. The printed
#' airfield and training signs are not in the data. The Malta inset of section A
#' is left out. Sea and lake hexes are not listed.
#'
#' @format `map_hexes`: one row per land hex with `hex`, `terrain`, `place`
#'   (`"major city"`, `"village"`, `"bir"`, `"oasis"`), `name`, `printed_name` (as
#'   on the sheet), `black_dot`, `doubt`, `coastal`, `region` (`"Libya"` or `"Egypt"`,
#'   divided by the dotted line printed on sheet C), `section`, and `scan_terrain` and
#'   `scan_coastal` as read before the places and ports of [locations] were joined.
#'   `coastal` is a hex with printed sea on at least a hundredth of it, or a port; a hex
#'   with land on at least a hundredth of it is a land hex. `map_sides`: `from`, `to`,
#'   `feature`; for slopes and escarpments `from` is the upper hex, and `"sea"` is a
#'   hexside that lies wholly in the sea between two coast hexes (10.21). `map_routes`:
#'   `from`, `to`, `type`, `state`.
#' @source Map sheets A to E of the 1979 game, read from scans; `data-raw/maps.R`
#'   and the text files in `data-raw/maps/`; reports in `audit/`.
#' @family map
#' @examples
#' dplyr::count(map_hexes, section, terrain)
#' dplyr::count(map_sides, feature)
#' dplyr::count(map_routes, type, state)
#' map_hexes[map_hexes$doubt, c("hex", "terrain")]
"map_hexes"

#' @rdname map_hexes
"map_sides"

#' @rdname map_hexes
"map_routes"
