rule_sources <- tribble(
  ~source, ~name, ~edition, ~date, ~url, ~licence, ~text_use, ~authority,
  "spi-1979", "SPI rulebook and charts", "first printing, 1979", "1979", "https://archive.org/details/campaign-for-north-africa", "copyright SPI", "case numbers and own wording only", "base",
  "spi-errata-1979-09", "SPI errata and addenda", "September 1979", "1979-09", "https://www.spigames.net/db_pages/ERR_CampaignforNorthAfrica.pdf", "copyright SPI", "case numbers and own wording only", "base",
  "sandfront", "Sandfront fill", "this package", NA, "https://github.com/sondreskarsten/sandfront-rules", "as this package", "own wording", "fill",
  "cna-living-d4fae30", "Living Rules (basmith7/cna)", "revision d4fae30", NA, "https://github.com/basmith7/cna", "not recorded", "ruling number and option number only", "variant",
  "text-edition-2021", "Rulebook edition in the Vassal module (Stone, Kirk)", "July 2021, in module 2.1.0", "2021-07", "https://vassalengine.org/library/projects/The_Campaign_for_North_Africa_The_Desert_War_1940-43", "not recorded", "case numbers and own wording only", "variant",
  "vassal-2.1.0", "Vassal module", "2.1.0, August 2025", "2025-08-24", "https://vassalengine.org/library/projects/The_Campaign_for_North_Africa_The_Desert_War_1940-43", "not recorded", "values and own wording only", "variant",
  "valefisk-video", "Valefisk, play-through video", "The 1,500 Hour Board Game, with his errata of 22 December 2026", NA, NA, "not recorded", "time stamps and own wording only", "variant"
)

rule_versions <- tribble(
  ~version, ~name, ~over, ~sources,
  "spi-1979", "SPI print of 1979 with the errata of September 1979", NA, "spi-1979, spi-errata-1979-09",
  "vassal-2.1.0", "Vassal module 2.1.0 with its rulebook edition of July 2021", "spi-1979", "vassal-2.1.0, text-edition-2021",
  "valefisk-video", "As Valefisk reads the rules in his play-through video", "spi-1979", "valefisk-video"
)

version_readings <- tribble(
  ~version, ~flag, ~reading, ~source, ~locator,
  "vassal-2.1.0", "F130", "B", "text-edition-2021", "11.32 of the edition"
)

# A cell in which a version differs from the print: the table and column are those of version_tables() in R/rulebook.R,
# base_value is the value of the print that the cell replaces. tab() stops when the base no longer holds it.
version_overlays <- tribble(
  ~version, ~table, ~key, ~column, ~value, ~base_value, ~source, ~locator,
  "vassal-2.1.0", "box_flak", "Tripoli", "points", "25", "26", "vassal-2.1.0", "main map, Tripoli box",
  "vassal-2.1.0", "port_start", "Tobruk 1", "level", "5", "2", "vassal-2.1.0", "set-up of the Italian campaign",
  "vassal-2.1.0", "set_up", "3 commonwealth 11", "at", "C3522", "C3532", "vassal-2.1.0", "set-up of Operation Crusader, 2nd South African Division",
  "vassal-2.1.0", "sgsu_cpa", "USAAF", "cpa", "25", "30", "vassal-2.1.0", "counters of the ground support units 66, 82 and 451 USAAF",
  "vassal-2.1.0", "track_events", "Selby Force disbanded", "stage", "2", "3", "vassal-2.1.0", "game track, box of game-turn 21",
  "vassal-2.1.0", "training_box", "axis", "box", "Gabes", "Tripoli", "vassal-2.1.0", "training symbol among the off-map boxes",
  "vassal-2.1.0", "arrivals", "138", "turn", "20", "51", "vassal-2.1.0", "game track, piece of the 22nd Armoured Brigade",
  "vassal-2.1.0", "arrivals", "138", "stage", "3", "2", "vassal-2.1.0", "game track, piece of the 22nd Armoured Brigade",
  "vassal-2.1.0", "arrivals", "143", "turn", "21", "20", "vassal-2.1.0", "game track, piece of the 22nd Guards Brigade",
  "vassal-2.1.0", "arrivals", "407", "stage", "1", "2", "vassal-2.1.0", "game track, piece of the 1st Free French Brigade",
  "vassal-2.1.0", "arrivals", "895", "turn", "21", "22", "vassal-2.1.0", "game track, piece of the 5th Panzer Regiment",
  "vassal-2.1.0", "arrivals", "895", "stage", "2", "1", "vassal-2.1.0", "game track, piece of the 5th Panzer Regiment",
  "vassal-2.1.0", "arrivals", "896", "stage", "1", "2", "vassal-2.1.0", "game track, piece of I/5 Panzer Battalion",
  "vassal-2.1.0", "arrivals", "897", "turn", "22", "24", "vassal-2.1.0", "game track, piece of II/5 Panzer Battalion",
  "vassal-2.1.0", "arrivals", "898", "turn", "24", "25", "vassal-2.1.0", "game track, piece of the 2nd Machinegun Battalion",
  "vassal-2.1.0", "arrivals", "898", "stage", "2", "3", "vassal-2.1.0", "game track, piece of the 2nd Machinegun Battalion",
  "vassal-2.1.0", "stacking", "650", "points", "5", "3", "vassal-2.1.0", "counter 136 GGFF",
  "vassal-2.1.0", "stacking", "722", "points", "0", "1", "vassal-2.1.0", "counter XV CD (Derna)",
  "vassal-2.1.0", "stacking", "917", "points", "3", "2", "vassal-2.1.0", "counter 200 (15)",
  "vassal-2.1.0", "stacking", "1020", "points", "3", "2", "vassal-2.1.0", "counter 155 (90 Le)",
  "vassal-2.1.0", "stacking", "421", "points", "3", "2", "vassal-2.1.0", "counter 1 Greek",
  "vassal-2.1.0", "stacking", "142", "points", "2", "3", "vassal-2.1.0", "counter Selby (Matruh)"
)

points <- filter(open_points, !is.na(question))

code <- unlist(map(list.files("R", "[.]R$", full.names = TRUE), readLines))
read_in_code <- unique(unlist(str_extract_all(code[!str_detect(code, "^\\s*#")], '(?<=")F[0-9]+(?=")')))

played_without_ruling <- c(F147 = "A", F148 = "A", F150 = "A", F154 = "A", F155 = "A")

rule_points <- points |>
  transmute(flag, kind = if_else(str_detect(a, "^the ruling is "), "value", "reading"), question, status, default, basis,
            effect = if_else(flag %in% read_in_code, "code", "none"),
            played_as = unname(played_without_ruling[flag]))

settled <- c(verified = "print", inferred = "print-inferred")

rule_readings <- points |>
  select(flag, status, default, A = a, B = b, C = c) |>
  pivot_longer(c(A, B, C), names_to = "reading", values_to = "text", values_drop_na = TRUE) |>
  left_join(select(rule_points, flag, kind), by = "flag") |>
  mutate(
    chosen = if_else(kind == "value", !is.na(default), !is.na(default) & default == reading),
    reading = if_else(kind == "value", "value", reading),
    standing = case_when(
      chosen & status %in% names(settled) ~ unname(settled[status]),
      chosen ~ "own-fill",
      status %in% names(settled) ~ "alternative",
      TRUE ~ "print-open"
    )
  ) |>
  select(flag, reading, text, standing)

listed <- tribble(
  ~flag, ~reading, ~source, ~role, ~locator, ~verdict,
  "F20", "A", "cna-living-d4fae30", "decides", "R-001 option 1", "is-print",
  "F20", "B", "cna-living-d4fae30", "lists", "R-001 option 2", "departs",
  "F204", "A", "cna-living-d4fae30", "lists", "R-015 option 1", "is-print",
  "F204", "B", "cna-living-d4fae30", "lists", "R-015 option 3", "departs",
  "F130", "B", "text-edition-2021", "decides", "11.32 of the edition", "departs",
  "F130", "A", "valefisk-video", "decides", "claim V472, 5:33:29", "is-print",
  "F206", "B", "valefisk-video", "decides", "his errata of 22 December 2026, section M", "is-print"
)

rule_holders <- rule_readings |>
  filter(standing %in% c("print", "print-inferred", "own-fill")) |>
  transmute(flag, reading, source = if_else(standing == "own-fill", "sandfront", "spi-1979"), role = "decides", locator = NA_character_,
            verdict = if_else(standing == "own-fill", "print-silent", "is-print")) |>
  bind_rows(listed) |>
  arrange(as.numeric(str_remove(flag, "F")), reading, source)

stopifnot(
  all(rule_holders$source %in% rule_sources$source),
  !anyDuplicated(rule_readings[c("flag", "reading")]),
  nrow(anti_join(rule_holders, rule_readings, by = c("flag", "reading"))) == 0,
  all(rule_holders$role %in% c("decides", "lists")),
  all(rule_holders$verdict %in% c("is-print", "is-erratum", "departs", "print-silent", "misreading", "not-compared")),
  all(rule_readings$standing %in% c("print", "print-inferred", "own-fill", "alternative", "print-open", "variant", "optional-print")),
  all(version_readings$version %in% rule_versions$version),
  all(version_overlays$version %in% rule_versions$version),
  all(version_overlays$version != "spi-1979"),
  all(version_overlays$source %in% rule_sources$source),
  !anyDuplicated(version_overlays[c("version", "table", "key", "column")]),
  all(is.na(rule_points$default[!is.na(rule_points$played_as)])),
  all(rule_points$effect[!is.na(rule_points$played_as)] == "code"),
  all(unlist(str_split(rule_versions$sources, ", ")) %in% rule_sources$source),
  nrow(anti_join(version_readings, filter(rule_holders, role == "decides"), by = c("flag", "reading", "source"))) == 0,
  all(rule_points$effect[match(version_readings$flag, rule_points$flag)] == "code")
)

dir.create("inst/variants", recursive = TRUE, showWarnings = FALSE)
write.csv(rule_points, "inst/variants/points.csv", row.names = FALSE, na = "")
write.csv(rule_readings, "inst/variants/readings.csv", row.names = FALSE, na = "")
write.csv(rule_sources, "inst/variants/sources.csv", row.names = FALSE, na = "")
write.csv(rule_holders, "inst/variants/holders.csv", row.names = FALSE, na = "")
write.csv(rule_versions, "inst/variants/versions.csv", row.names = FALSE, na = "")
write.csv(version_readings, "inst/variants/version_readings.csv", row.names = FALSE, na = "")
write.csv(version_overlays, "inst/variants/version_overlays.csv", row.names = FALSE, na = "")
