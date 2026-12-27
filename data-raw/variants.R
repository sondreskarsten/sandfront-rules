rule_sources <- tribble(
  ~source, ~name, ~edition, ~date, ~url, ~licence, ~text_use, ~authority,
  "spi-1979", "SPI rulebook and charts", "first printing, 1979", "1979", "https://archive.org/details/campaign-for-north-africa", "copyright SPI", "case numbers and own wording only", "base",
  "spi-errata-1979-09", "SPI errata and addenda", "September 1979", "1979-09", "https://www.spigames.net/db_pages/ERR_CampaignforNorthAfrica.pdf", "copyright SPI", "case numbers and own wording only", "base",
  "sandfront", "Sandfront fill", "this package", NA, "https://github.com/sondreskarsten/sandfront-rules", "as this package", "own wording", "fill",
  "cna-living-d4fae30", "Living Rules (basmith7/cna)", "revision d4fae30", NA, "https://github.com/basmith7/cna", "not recorded", "ruling number and option number only", "variant"
)

points <- filter(open_points, !is.na(question))

code <- unlist(map(list.files("R", "[.]R$", full.names = TRUE), readLines))
read_in_code <- unique(unlist(str_extract_all(code[!str_detect(code, "^\\s*#")], '(?<=")F[0-9]+(?=")')))

rule_points <- points |>
  transmute(flag, kind = if_else(str_detect(a, "^the ruling is "), "value", "reading"), question, status, default, basis,
            effect = if_else(flag %in% read_in_code, "code", "none"))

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
  "F204", "B", "cna-living-d4fae30", "lists", "R-015 option 3", "departs"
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
  all(rule_sources$authority[match(rule_holders$source[rule_holders$role == "decides" & rule_holders$verdict == "is-print" & rule_holders$source != "cna-living-d4fae30"], rule_sources$source)] == "base")
)

dir.create("inst/variants", recursive = TRUE, showWarnings = FALSE)
write.csv(rule_points, "inst/variants/points.csv", row.names = FALSE, na = "")
write.csv(rule_readings, "inst/variants/readings.csv", row.names = FALSE, na = "")
write.csv(rule_sources, "inst/variants/sources.csv", row.names = FALSE, na = "")
write.csv(rule_holders, "inst/variants/holders.csv", row.names = FALSE, na = "")
