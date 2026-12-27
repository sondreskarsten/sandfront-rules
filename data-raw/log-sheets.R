library(dplyr)
library(purrr)
library(tidyr)
library(tibble)
library(stringr)

source_sheets <- jsonlite::fromJSON("data-raw/json/log_sheets.json", simplifyVector = FALSE)
`%||%` <- rlang::`%||%`

labels_of <- function(x) map_chr(x, \(y) y %||% NA_character_)
doubt_of <- function(flags, texts = source_sheets$flags) {
  if (length(flags) == 0) NA_character_ else paste(unlist(texts[unlist(flags)]), collapse = " ")
}

column_rows <- function(columns) {
  map(columns, \(k) tibble(group = k$group %||% NA_character_, field = k$label, type = k$type %||% NA_character_,
                           copies = k[["repeat"]] %||% 1L, lines = k$lines %||% 1L)) |>
    list_rbind()
}

box_rows <- function(p) {
  boxes <- as.integer(unlist(p$layout %||% p$count))
  symbols <- p$symbols %||% list()
  by_row <- if (length(symbols) > 0 && is.list(symbols[[1]])) map(symbols, labels_of) else rep(list(labels_of(symbols)), length(boxes))
  tibble(line = seq_along(boxes), boxes = boxes) |>
    mutate(symbol = map2(by_row, boxes, \(s, n) rep_len(if (length(s) == 0) NA_character_ else s, n))) |>
    unnest_longer(symbol) |>
    mutate(field = NA_character_, type = "unit box") |>
    select(line, field, type, symbol)
}

part_rows <- function(p) {
  rows <- switch(p$kind,
    unit_boxes = box_rows(p),
    fields = tibble(field = labels_of(p$fields)),
    grid = expand_grid(line = seq_along(p$rows), field = labels_of(p$columns)) |>
      mutate(group = labels_of(p$rows)[line]),
    table = column_rows(p$columns) |> mutate(rows = p$rows),
    repeated_block = imap(unlist(p$rows), \(n, i) bind_rows(
      tibble(field = labels_of(p$block$header)),
      column_rows(p$block$columns) |> mutate(rows = n)
    ) |> mutate(line = i)) |> list_rbind(),
    blank_cells = tibble(field = NA_character_, rows = p$rows, copies = p$columns),
    free_text = tibble(field = p$section, type = "free text")
  )
  rows |>
    mutate(section = p$section %||% p$name %||% NA_character_, kind = p$kind,
           note = p$note %||% p$row_formula %||% NA_character_, doubt = doubt_of(p$flags))
}

log_sheets <- map(source_sheets$forms, \(f) tibble(
  form = f$id, title = f$title, contents_name = f$contents_name %||% f$title, case = f$case, user = f$group,
  one_per = f$one_per, doubt = doubt_of(f$flags)
)) |>
  list_rbind()

log_sheet_fields <- map(source_sheets$forms, \(f) {
  header <- tibble(part = 0L, kind = "header", field = labels_of(f$header))
  parts <- imap(f$parts, \(p, i) part_rows(p) |> mutate(part = i)) |> list_rbind()
  bind_rows(header, parts) |> mutate(form = f$id)
}) |>
  list_rbind() |>
  mutate(copies = coalesce(copies, 1L), lines = coalesce(lines, 1L), rows = coalesce(rows, 1L)) |>
  select(form, part, kind, section, line, group, field, type, symbol, rows, copies, lines, note, doubt)

unit_forms <- c("armored_division", "infantry_division", "brigade")
goods <- c(Ammo = "ammunition", Ammunition = "ammunition", Fuel = "fuel", Stores = "stores", Water = "water")
truck_sizes <- c(Light = "units$light", Medium = "units$medium", Med = "units$medium", Heavy = "units$heavy")
good_of <- function(section, group, field) {
  named <- coalesce(goods[section], goods[group], goods[str_remove(field, " Pts\\.$")])
  if_else(is.na(named), NA_character_, paste0("supplies$", named))
}
one_field <- tribble(
  ~form, ~field, ~held_in,
  "field_commander", "Units", "units$name",
  "field_commander", "CPA", "unit_cpa()",
  "field_commander", "Capability Points Expended", "units$cp_spent",
  "field_commander", "Cohesion", "units$cohesion",
  "field_commander", "Breakdown Points", "units$bp",
  "field_commander", "Offense", "actual_points()",
  "field_commander", "Defense", "actual_points()",
  "vehicle_repair", "Vehicle Location", "vehicles$hex",
  "vehicle_repair", "Vehicle Type", "vehicles$model",
  "vehicle_repair", "Nr. of Vehicles", "vehicles$toe",
  "vehicle_repair", "State", "vehicles$status, vehicles$holder",
  "naval_convoy", "Convoy Lane", "convoys$lane",
  "naval_convoy", "Game Turn", "convoys$turn",
  "naval_convoy", "Op Stage", "convoys$stage",
  "naval_convoy", "Tonnage", "convoys$tons",
  "naval_convoy", "Trucks", "pool$item, pool$lane",
  "naval_convoy", "Infantry", "pool$item, pool$lane",
  "naval_convoy", "Other", "pool$item, pool$lane",
  "pow_control", "Hex Nr.", "prisoners$hex",
  "pow_control", "POW Camp", "prisoners$points",
  "pow_control", "Guards Marker", "prisoners$guards",
  "pow_control", "Prisoners Marker", "prisoners$points",
  "pow_control", "Unit(s) of Origin", "marks$subject",
  "sgsu", "SGSU", "units$name",
  "sgsu", "Hex", "planes$base",
  "sgsu", "AC Type", "planes$plane",
  "sgsu", "ID", "planes$count",
  "sgsu", "Pilot", "planes$pilot",
  "sgsu", "Fuel", "planes$fuelled",
  "sgsu", "Ready", "planes$refitted",
  "sgsu", "Ammo", "planes$armed",
  "sgsu", "Mission", "planes$mission",
  "air_mission", "Target Hex", "planes$target",
  "air_mission", "Mission Type", "planes$mission",
  "air_mission", "Base of Origin", "planes$base",
  "trucks", "Hex Nr.", "units$hex",
  "trucks", "CP's Expended", "units$cp_spent",
  "trucks", "Truck Nr.", "units$unit_id",
  "trucks", "Combat Arms & Prisoners", "units$attached_to",
  "supply_dump", "Hex Nr.", "supplies$hex",
  "supply_dump", "Supply Dump Nr.", NA,
  "forces_supply_summary", "Stores (once a week)", "stores_use()",
  "forces_supply_summary", "Total Trucks (Convoy Pts.)", "units$light, units$medium, units$heavy",
  "forces_supply_summary", "Fuel: Air Force", "maintenance_supplies()",
  "forces_supply_summary", "Fuel: Combat Units Max.", "fuel_use()",
  "forces_supply_summary", "Fuel: Combat Units Min.", "fuel_use()",
  "forces_supply_summary", "Ammo: Combat Units", "ammunition_use()",
  "forces_supply_summary", "Ammo: Air Force", "maintenance_supplies()",
  "forces_supply_summary", "Dump/Trucks (page )", "supplies$kind"
)
log_sheet_fields <- log_sheet_fields |>
  left_join(one_field, by = c("form", "field"), relationship = "many-to-one") |>
  mutate(held_in = case_when(
    form == "supply_requisition" | kind == "blank_cells" ~ NA,
    form %in% unit_forms & kind == "unit_boxes" ~ "strength$model, strength$toe, units$attached_to",
    form == "naval_convoy" & group %in% "Supplies" ~ paste0("convoys$", goods[field]),
    form %in% unit_forms & kind == "header" ~ if_else(field == "Basic Morale", "units$basic_morale", "units$name"),
    form %in% unit_forms & field == "Cohesion" ~ "units$cohesion",
    form %in% unit_forms & section == "Combat Information" ~ if_else(field == "Anti-Aircraft", "raw_points()", "actual_points()"),
    form %in% unit_forms & field == "Notes" ~ "units$garrison, units$engineering, units$assigned_to, units$no_stores, units$no_water",
    section == "1st Line Trucks" & group %in% "Empty" | group %in% "Empty Trucks" ~ "truck_load()",
    section == "1st Line Trucks" | group %in% "Total Truck Pts." ~ unname(truck_sizes[field]),
    field == "Trucks with" | form %in% unit_forms & field == "Trucks" & !is.na(section) & section != "Infantry/Guns" ~ "truck_load()",
    form %in% unit_forms & field %in% c("Gun Points", "Infantry Points", "Trucks") | section %in% "Infantry/Guns" ~ "strength$toe",
    group %in% "Guards" & field == "Nr. Points" ~ "prisoners$guards",
    group %in% "Guards" & field == "CP's Expended" ~ "units$cp_spent",
    group %in% "Prisoners" & field == "Nr. Points" ~ "prisoners$points",
    group %in% "Prisoners" & field == "CP's Expended" ~ "marks$value",
    field %in% c("Front Line (approx)", "Other (approx)") ~ "stores_use()",
    !is.na(held_in) ~ held_in,
    .default = good_of(section, group, field)
  )) |>
  relocate(held_in, .before = doubt)

# The table and column of fill_log_sheets() for each printed field.
goods_column <- function(section, group, field) unname(coalesce(goods[section], goods[group], goods[str_remove(field, " Pts\\.$")]))
filled_field <- tribble(
  ~form, ~field, ~filled_in,
  "field_commander", "Front Line (approx)", "counters$stores_need",
  "field_commander", "Other (approx)", "counters$stores_need",
  "field_commander", "Units", "counters$counter",
  "field_commander", "CPA", "counters$cpa",
  "field_commander", "Capability Points Expended", "counters$cp_spent",
  "field_commander", "Cohesion", "counters$cohesion",
  "field_commander", "Breakdown Points", "counters$breakdown_points",
  "field_commander", "Offense", "counters$close_assault_attack",
  "field_commander", "Defense", "counters$close_assault_defense",
  "field_commander", "Fuel", "counters$fuel",
  "field_commander", "Ammo", "counters$ammunition",
  "vehicle_repair", "Vehicle Location", "vehicles$hex",
  "vehicle_repair", "Vehicle Type", "vehicles$model",
  "vehicle_repair", "Nr. of Vehicles", "vehicles$toe",
  "vehicle_repair", "State", "vehicles$status, vehicles$nation",
  "naval_convoy", "Convoy Lane", "naval_convoys$lane, naval_convoys$ship",
  "naval_convoy", "Game Turn", "naval_convoys$arrives_turn",
  "naval_convoy", "Op Stage", "naval_convoys$arrives_stage",
  "naval_convoy", "Tonnage", "naval_convoys$tons",
  "naval_convoy", "Ammo", "naval_convoys$ammunition",
  "naval_convoy", "Fuel", "naval_convoys$fuel",
  "naval_convoy", "Stores", "naval_convoys$stores",
  "naval_convoy", "Trucks", "naval_convoys$trucks",
  "naval_convoy", "Infantry", "naval_convoys$infantry",
  "naval_convoy", "Other", "naval_convoys$other, naval_replacements$item",
  "pow_control", "Hex Nr.", "prisoners$hex",
  "pow_control", "POW Camp", "prisoners$camp",
  "pow_control", "Guards Marker", "guards$marker",
  "pow_control", "Unit(s) of Origin", "guards$origin",
  "sgsu", "SGSU", "squadrons$squadron",
  "sgsu", "Hex", "squadrons$base",
  "sgsu", "AC Type", "squadrons$plane",
  "sgsu", "ID", "planes$id",
  "sgsu", "Pilot", "planes$pilot, planes$pilot_rating",
  "sgsu", "Fuel", "planes$fuelled",
  "sgsu", "Ready", "planes$ready",
  "sgsu", "Ammo", "planes$armed",
  "sgsu", "Mission", "planes$mission, planes$target",
  "air_mission", "Target Hex", "air_missions$target",
  "air_mission", "Mission Type", "air_missions$mission",
  "air_mission", "Base of Origin", "air_missions$base, air_missions$planes",
  "trucks", "Hex Nr.", "truck_convoys$hex",
  "trucks", "CP's Expended", "truck_convoys$cp_spent",
  "trucks", "Truck Nr.", "truck_convoys$unit_id",
  "trucks", "Combat Arms & Prisoners", "riders$unit, riders$toe",
  "supply_dump", "Hex Nr.", "dumps$hex",
  "forces_supply_summary", "Stores (once a week)", "supply_needs$stores",
  "forces_supply_summary", "Total Trucks (Convoy Pts.)", "supply_needs$convoy_trucks",
  "forces_supply_summary", "Fuel: Air Force", "supply_needs$air_fuel",
  "forces_supply_summary", "Fuel: Combat Units Max.", "supply_needs$combat_fuel",
  "forces_supply_summary", "Fuel: Combat Units Min.", "supply_needs$combat_fuel_step",
  "forces_supply_summary", "Ammo: Combat Units", "supply_needs$combat_ammunition",
  "forces_supply_summary", "Ammo: Air Force", "supply_needs$air_ammunition",
  "forces_supply_summary", "Dump/Trucks (page )", "supply_stocks$place",
  "supply_requisition", "Unit", "requisitions$counter",
  "supply_requisition", "\"Empty\" Trucks", "requisitions$empty_light, requisitions$empty_medium, requisitions$empty_heavy",
  "supply_requisition", "Replacement Points", "requisitions$replacement_points"
)
combat_columns <- c(`Anti-Aircraft` = "anti_air", Barrage = "barrage", `Anti-Armor` = "anti_armor", `Off Close Assault` = "close_assault_attack",
                    `Def Close Assault` = "close_assault_defense")
note_columns <- "counters$morale, counters$assigned_to, counters$water_need, boxes$section, boxes$assigned_to, boxes$garrison, boxes$engineering, boxes$no_water, boxes$no_stores"
box_columns <- paste0("boxes$", c("unit", "model", "cpa", "fuel_rate", "bar", "toe", "barrage", "vulnerability", "anti_armor", "armor_protection",
                                  "close_assault_attack", "close_assault_defense", "anti_air", "detached"), collapse = ", ")
log_sheet_fields <- log_sheet_fields |>
  left_join(filled_field, by = c("form", "field"), relationship = "many-to-one") |>
  mutate(filled_in = case_when(
    form %in% unit_forms & kind == "unit_boxes" ~ box_columns,
    kind == "blank_cells" | field %in% "Notes" ~ note_columns,
    form %in% unit_forms & kind == "header" ~ if_else(field == "Basic Morale", "counters$basic_morale", "counters$counter"),
    form %in% unit_forms & field %in% "Cohesion" ~ "counters$cohesion",
    form %in% unit_forms & section %in% "Combat Information" ~ paste0("counters$", combat_columns[field]),
    form %in% unit_forms & field %in% c("Points", "Gun Points", "Infantry Points") ~ "truck_loads$points, truck_loads$cargo",
    form %in% unit_forms | group %in% c("Total Truck Pts.", "Empty Trucks") | field %in% "Trucks with" ~ "truck_loads$trucks, truck_loads$truck, truck_loads$cargo",
    group %in% "Guards" & field == "Nr. Points" ~ "guards$points",
    group %in% "Guards" & field == "CP's Expended" ~ "guards$cp_spent",
    group %in% "Prisoners" & field == "Nr. Points" ~ "prisoners$points",
    group %in% "Prisoners" & field == "CP's Expended" ~ "prisoners$cp_spent",
    form == "supply_dump" & is.na(filled_in) & field != "Supply Dump Nr." ~ paste0("dumps$", goods_column(section, group, field)),
    form == "forces_supply_summary" & is.na(filled_in) ~ paste0("supply_stocks$", goods_column(section, group, field)),
    form == "supply_requisition" & is.na(filled_in) ~ paste0("requisitions$", goods_column(section, group, field)),
    .default = filled_in
  )) |>
  relocate(filled_in, .after = held_in)

usethis::use_data(log_sheets, log_sheet_fields, overwrite = TRUE, compress = "xz")
