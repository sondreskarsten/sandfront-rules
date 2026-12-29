#' Scenarios
#'
#' `scenario_list()` lists the scenarios of sections 60 to 64 with their first and
#' last stage (59.11, 59.12, 60.21, 60.22, 60.23, 61.1, 61.2, 62.2, 63.1, 63.2,
#' 64.2). `scenario_setup()` reads the land set-up of a scenario as 59.2 tells: one
#' row for each entry, with the units of [order_of_battle] it stands for after the
#' parts marked det and less are taken out and those marked assg and att are added,
#' the place or area it may stand in and its first line trucks (59.42). Column `now`
#' holds the formation a line says the units are assigned to by then, 0 for
#' independent (62.31, 63.41); `scenario_game()` and `place_setup()` assign them so.
#' `scenario_game()` starts a game at the first stage of the scenario. It places
#' every entry that the set-up fixes in one hex or box, the dumps with a place
#' (59.51), the works, ports and repair facilities of the scenario
#' ([scenario_conditions()]) and the changes of strength the scenario orders
#' (60.41, 61.32, 61.41, 62.32, 62.42, 63.32, 63.41, 63.42), and gives the initiative
#' to the side that holds it at the start by the scenario (7.15, 60.6, 61.5, 62.7,
#' 63.6, 64.4; [scenario_initiative()]). What the owner may place
#' freely stays in `state$setup` with `placed` `FALSE` and in [setup_pools()], to
#' be placed with [place_setup()], [place_setup_dump()], [place_setup_trucks()] and
#' [place_setup_work()]. Hexes are those of the printed maps whatever map the game
#' has. The whole set-up is in [scenarios].
#'
#' The campaign of 64.3 uses the set-up of section 60 from game-turn 1 and that of
#' section 61 from game-turn 26.
#'
#' @section Open points:
#' The functions of this page read these open points of the rulebook; [set_rulings()]
#' chooses another reading for a game and [rulings()] lists them all. The status is that of
#' [open_points]: `verified` and `inferred` points are settled from the documentation, a point
#' marked `ruling needed` or `unverifiable` is not, and its reading played is a fill.
#'
#' * F73 (inferred): When does the Long Retreat end? Played, reading A: with December IV 1942. Reading B:
#'   with game-turn 111, stage 1.
#' * F202 (inferred): Do units start a scenario with fuel in their own tanks? Played, reading A: no: only
#'   the listed dumps and loaded trucks hold supplies. Reading B: yes, their full capacity
#'   (49.14).
#' @param name Name of a scenario.
#' @param side `"axis"`, `"commonwealth"` or `NULL` for both.
#' @param map A map, see [campaign_map()].
#' @param logistics,air,strict See [game_new()].
#' @param rulings Named list of choices on open points, as for [set_rulings()];
#'   the scenario is set up by them and the game records them.
#' @param version Name of a version of the game, see [versions()].
#'
#' @returns A tibble; `scenario_game()` a game.
#' @family game state
#' @export
#' @examples
#' scenario_list()
#' scenario_setup("Graziani's Offensive", "commonwealth")
#' game <- scenario_game("Graziani's Offensive")
#' table(game$setup$placed)
scenario_list <- function() {
  map(scenarios, \(group) {
    map(group$scenarios, \(s) {
      end <- if (is.numeric(unlist(s$end))) unlist(s$end) else c(if (ruling("F73") == "A") 110 else 111, if (ruling("F73") == "A") 3 else 1)
      tibble(group = group$group, case = s$case, name = s$name, start_turn = s$start[[1]], start_stage = s$start[[2]],
             end_turn = end[1], end_stage = end[2], victory = s$victory)
    }) |> list_rbind()
  }) |>
    list_rbind() |>
    filter(!duplicated(.data$name, fromLast = TRUE))
}

scenario_group <- function(name) {
  listed <- scenario_list()
  row <- match(name, listed$name)
  if (is.na(row)) abort(paste0("Unknown scenario: ", name, ". See scenario_list()."))
  group <- listed$group[row]
  if (!is.null(scenarios[[group]]$axis)) return(scenarios[[group]])
  scenarios[[if (listed$start_turn[row] == 1) 1 else 2]]
}

unit_key <- function(x, listed = FALSE) {
  x <- str_replace_all(x, "\\((M|L)\\)", " \\1tank ")
  x <- if (listed) str_remove(x, "\\s*[\\(\\[,].*$") else str_remove_all(x, "\\([^)]*\\)")
  x <- x |>
    str_to_lower() |>
    str_replace_all("(\\d+)(st|nd|rd|th)\\b", "\\1") |>
    str_replace_all("['\"]", "") |>
    str_replace_all("new zealand", "nz") |>
    str_replace_all("south african|s\\. african|south africa\\b", "sa") |>
    str_replace_all("anti-tank|antitank", "at") |>
    str_replace_all("anti-aircraft|anti-air", "aa") |>
    str_replace_all("royal northumberland fusiliers", "rnf") |>
    str_replace_all("medium field arty", "medium arty") |>
    str_replace_all("libyan infantry hq", "libyan div") |>
    str_replace_all("heavy weapons coys?", "schwinf coy") |>
    str_replace_all("\\b(\\d)/(\\d)ar\\b", "\\1 \\2 arty rgpp") |>
    str_replace_all("layforce", "a special service bde") |>
    str_replace_all("ggff", "giovani fascisti") |>
    str_replace_all("frontier force rfl", "ffr") |>
    str_replace_all("sp arty", "articelere") |>
    str_replace_all("kings own rifles", "kings own royal") |>
    str_replace_all("^15/200 krad", "15 krad") |>
    str_replace_all("^2 bn 104 inf regt", "ii/104 schutzen bn") |>
    str_replace_all("^(2/[12]) a field", "\\1 aus field") |>
    str_replace_all("^106 at regt", "106 royal horse arty") |>
    str_replace_all("^190 at$", "190 pzjg") |>
    str_replace_all("^(104|155|200) regts?$", "\\1 schutzen") |>
    str_replace_all("^4/8 hus(sars)?$", "8 hussars") |>
    str_replace_all("^12/15 aus", "2/15 aus") |>
    str_replace_all("^7 sa armou?red car", "7 sa recce") |>
    str_replace_all("^(hammerforce: )?4/6 (?=sa armou?red car)", "4 ") |>
    str_replace_all("(?<=[a-z])/(?=[a-z])", " ") |>
    str_replace_all("[,.;:]", " ") |>
    str_squish()
  words <- c(hq = "", regt = "", regts = "", regiment = "", bn = "", bns = "", the = "", of = "", division = "div", brigade = "bde",
             artillery = "arty", artiglieri = "arty", artiglierie = "arty", artigliera = "arty", artiglieria = "arty", rtr = "royal tank",
             rha = "royal horse arty", ryl = "royal", hus = "hussars", gds = "guards", armoured = "armored", `in` = "indian",
             australian = "aus", inf = "infantry", lt = "light", machinegun = "mg", cp = "corps", lib = "libyan", aufklarungs = "recce",
             panzerjager = "pzjg", panzerjaeger = "pzjg", rifle = "schutzen", motor = "mtr", marines = "marine", french = "fr",
             company = "coy", coys = "coy", koy = "coy", detachment = "det", raggruppamento = "rgpp", rgppmnto = "rgpp", genova = "genoa",
             trivoli = "trivioli", yeomanry = "yeoman", foresters = "forresters", engineers = "engineer", cav = "cavalry",
             machinegewehr = "mg", fusilier = "fusiliers", middelandse = "middellandse", derby = "derbyshire", rajp = "rajputana",
             rajput = "rajputana", rajputanis = "rajputana", scotts = "scots",
             baluchis = "baluch", sikh = "sikhs", bdes = "bde")
  map_chr(str_split(x, " "), \(parts) {
    swapped <- if_else(parts %in% names(words), unname(words[parts]), parts)
    str_squish(paste(swapped[swapped != ""], collapse = " "))
  }) |>
    str_replace("^1 articelere", "i articelere") |>
    str_replace("^2 articelere", "ii articelere")
}

oob_keys <- function() unit_key(order_of_battle$name)

arrived_by <- function(id, turn, stage = 1) {
  row <- match(id, order_of_battle$unit_id)
  at <- order_of_battle$arrives_turn[row]
  part <- coalesce(suppressWarnings(as.numeric(order_of_battle$arrives_stage[row])), 1)
  is.na(at) | at < turn | (at == turn & part <= stage)
}

match_unit <- function(name, side, code = NA_character_, used = integer(), keys = oob_keys()) {
  key <- unit_key(name, listed = TRUE)
  extra <- c(Ar = "arty", AT = "at", AA = "aa")[code]
  if (!is.na(extra) && !str_detect(key, paste0("\\b", extra, "\\b"))) key <- paste(key, extra)
  open <- order_of_battle$side == side & !order_of_battle$unit_id %in% used & !order_of_battle$heading_only %in% TRUE & !order_of_battle$details_on_other_sheet
  pick <- function(found) if (length(found) == 0) NA_integer_ else order_of_battle$unit_id[found[1]]
  exact <- which(open & keys == key)
  size <- str_extract(name, "\\b(Regt|Bn|Bde|Div|Coy)\\b")
  if (length(exact) > 1 && !is.na(size)) {
    sized <- exact[str_detect(order_of_battle$name[exact], paste0("\\b", size, "\\b"))]
    if (length(sized) > 0) exact <- sized
  }
  if (length(exact) > 0) return(pick(exact))
  mine <- str_split_1(key, " ")
  theirs <- str_split(keys, " ")
  inside <- which(open & map_lgl(theirs, \(t) all(mine %in% t)))
  if (length(mine) == 1 && length(inside) != 1) inside <- integer()
  if (length(inside) > 0) {
    surplus <- lengths(theirs[inside]) - length(mine)
    best <- inside[surplus == min(surplus)]
    if (length(best) == 1 || length(unique(keys[best])) == 1) return(pick(best))
  }
  around <- which(open & lengths(theirs) >= 2 & map_lgl(theirs, \(t) all(t %in% mine)))
  if (length(around) > 0) {
    surplus <- length(mine) - lengths(theirs[around])
    best <- around[surplus == min(surplus)]
    if (length(best) == 1) return(pick(best))
  }
  loose <- which(open & str_replace_all(keys, "/", " ") == str_replace_all(key, "/", " "))
  pick(loose)
}

split_top <- function(x, sep = ";") {
  chars <- str_split_1(x, "")
  depth <- cumsum(chars %in% c("(", "[")) - cumsum(chars %in% c(")", "]"))
  cut <- chars == sep & depth == 0
  parts <- split(chars, cumsum(cut))
  unname(str_squish(map_chr(parts, \(p) paste(p[p != sep | seq_along(p) > 1], collapse = ""))))
}

#' Notation of a set-up entry
#'
#' `setup_notation()` reads one entry of a scenario set-up by the conventions of
#' 59.2: the kind of unit as the first item in the parentheses (I infantry, R
#' recce, T tank, Ar artillery, AT anti-tank, AA anti-air, HQ headquarters counter
#' only), the parent after it, and the lists that follow the words det (assigned
#' units that stand elsewhere), less (assigned units the formation lacks), assg
#' (units added, which may be detached), att (units attached but not assigned) and
#' consists of (a roster that replaces the one of the unit sheet). `unit_abbreviation()`
#' spells out the abbreviations of the set-ups.
#'
#' @param unit An entry of a set-up.
#' @param x Abbreviations.
#'
#' @returns `setup_notation()` a list with `name`, `type`, `parent`, `det`, `less`,
#'   `assg`, `att` and `consists`, and the formation it is `now` assigned to; `unit_abbreviation()` a character vector.
#' @family scenarios
#' @export
#' @examples
#' setup_notation("7 Support Group (7; det 11 Hus [R], 4 RHA; assg 1 Light AA, 60 Field Arty)")
#' setup_notation("3 RHA (AT, 7 Spt/7)")$type
#' unit_abbreviation(c("Cp", "CCNN", "Gaf"))
setup_notation <- function(unit = "3 RHA (AT, 7 Spt/7)") {
  name <- str_squish(str_remove(unit, "\\s*\\((?!M\\)|L\\)).*$"))
  inside <- str_match(unit, "\\((?!M\\)|L\\))(.*)\\)\\s*$")[, 2]
  out <- list(name = name, type = NA_character_, parent = NA_character_, det = character(), less = character(), assg = character(),
              att = character(), consists = character(), now = NA_character_)
  if (is.na(inside)) return(out)
  codes <- c(I = "infantry", R = "recce", T = "tank", Ar = "artillery", AT = "anti-tank", AA = "anti-air", HQ = "headquarters")
  for (part in split_top(inside, ";")) {
    word <- str_extract(part, "^(det|less|assg|att|consists of)\\b")
    if (is.na(word)) {
      items <- split_top(part, ",")
      if (items[1] %in% names(codes)) {
        out$type <- unname(codes[items[1]])
        items <- items[-1]
      }
      now <- if (any(items == "independent")) "independent" else str_match(items, "^now assg to (.*)$")[, 2]
      out$now <- coalesce(out$now, c(stats::na.omit(now), NA_character_)[1])
      items <- items[!str_detect(items, "^(printed|no parent|independent|see |TOE|now |LTC|in training)")]
      if (length(items) > 0) out$parent <- items[1]
      next
    }
    items <- split_top(str_squish(str_remove(part, paste0("^", word))), ",")
    slot <- if (word == "consists of") "consists" else word
    out[[slot]] <- c(out[[slot]], items)
  }
  out
}

#' @rdname setup_notation
#' @export
unit_abbreviation <- function(x = "Bde") {
  known <- c(Div = "division", Bde = "brigade", Regt = "regiment", Bn = "battalion", Coy = "company", In = "Indian", Gds = "Guards",
             RTR = "Royal Tank Regiment", RHA = "Royal Horse Artillery", Hus = "Hussars", SA = "South African", NZ = "New Zealand",
             Cp = "corps", CLY = "County of London Yeomanry", Gaf = "garrison troops", GaF = "garrison troops", CCNN = "Blackshirts",
             `*` = "no parent organization")
  unname(known[x])
}

type_code <- function(unit) {
  inside <- str_match(unit, "\\((?!M\\)|L\\))([A-Za-z]+)[,;\\)]")[, 2]
  if_else(inside %in% c("I", "R", "T", "Ar", "AT", "AA", "HQ"), inside, NA_character_)
}

# A unit attached to a division of another sheet has a line without figures on the sheet of that division. The unit is
# the line with the figures; the other line names the formation it starts or arrives attached to.
detail_row <- function(id) {
  rows <- match(id, order_of_battle$unit_id)
  figures <- which(!order_of_battle$details_on_other_sheet)
  key <- paste(order_of_battle$side, order_of_battle$name)
  if_else(order_of_battle$details_on_other_sheet[rows], order_of_battle$unit_id[figures[match(key[rows], key[figures])]], as.integer(id))
}

parent_row <- function(id) {
  rows <- match(id, order_of_battle$unit_id)
  detail_row(order_of_battle$unit_id[match(paste(order_of_battle$side, order_of_battle$parent)[rows], paste(order_of_battle$side, order_of_battle$name))])
}

# Notes of the unit sheets: the first headquarters takes over the units of the second when it arrives. The sheets list them under the first.
taken_over <- c("7th Motor Bde HQ" = "7th Support Group HQ", "32nd Army Tank Bde HQ" = "3rd Armored Bde HQ", "21st Panzer Div HQ" = "5th Light Panzer Div HQ")

earlier_home <- function(id) {
  before <- taken_over[order_of_battle$name[match(id, order_of_battle$unit_id)]]
  coalesce(order_of_battle$unit_id[match(before, order_of_battle$name)], id)
}

# A unit belongs to the headquarters that is in play, the one of its sheet or the one that it had before.
settle_homes <- function(state) {
  for (now in names(taken_over)) {
    new <- order_of_battle$unit_id[match(now, order_of_battle$name)]
    old <- order_of_battle$unit_id[match(taken_over[[now]], order_of_battle$name)]
    if (new %in% state$units$unit_id == old %in% state$units$unit_id) next
    here <- if (new %in% state$units$unit_id) c(old, new) else c(new, old)
    state$units$assigned_to[state$units$assigned_to %in% here[1]] <- here[2]
  }
  state
}

starting_home <- function(id) {
  copies <- order_of_battle$unit_id[order_of_battle$details_on_other_sheet]
  coalesce(parent_row(copies[match(id, detail_row(copies))]), parent_row(id))
}

attach_at_start <- function(state, ids, apart = integer()) {
  homes <- starting_home(ids)
  homes <- if_else(homes %in% state$units$unit_id, homes, earlier_home(homes))
  at <- match(homes, state$units$unit_id)
  rows <- match(ids, state$units$unit_id)
  joins <- !is.na(at) & !is.na(rows) & !ids %in% apart
  joins[joins] <- is.na(state$units$attached_to[rows[joins]]) & state$units$hex[at[joins]] == state$units$hex[rows[joins]]
  state$units$attached_to[rows[joins]] <- homes[joins]
  state
}

# 59.2, 4.25: the units an entry adds to a formation are assigned to it, and all units of the entry in its hex start attached.
join_entry <- function(state, entry) {
  main <- entry$unit_id
  row <- match(main, state$units$unit_id)
  if (is.na(row) || entry$whole || !state$units$headquarters[row]) return(state)
  loose <- setdiff(entry$units[[1]], c(main, entry$apart[[1]]))
  homes <- filter(entry$homes[[1]], .data$unit %in% loose, .data$home %in% state$units$unit_id)
  at <- match(homes$unit, state$units$unit_id)
  homes <- homes[!is.na(at), ]
  at <- at[!is.na(at)]
  state$units$assigned_to[at[homes$assigned]] <- homes$home[homes$assigned]
  beside <- state$units$hex[at] == state$units$hex[match(homes$home, state$units$unit_id)]
  state$units$attached_to[at[beside]] <- homes$home[beside]
  rest <- state$units$unit_id %in% loose & is.na(state$units$attached_to) & state$units$hex == state$units$hex[row]
  state$units$attached_to[rest] <- main
  state
}

descendants <- function(id) {
  repeat {
    heads <- order_of_battle$name[match(id, order_of_battle$unit_id)]
    more <- order_of_battle$unit_id[order_of_battle$parent %in% c(heads, names(taken_over)[taken_over %in% heads]) &
                                      order_of_battle$side %in% order_of_battle$side[match(id, order_of_battle$unit_id)]]
    all <- union(id, more)
    if (length(all) == length(id)) return(unique(detail_row(id[!order_of_battle$heading_only[match(id, order_of_battle$unit_id)] %in% TRUE])))
    id <- all
  }
}

gazetteer <- function() {
  if (is.null(derived_cache$places)) derived_cache$places <- read_gazetteer()
  derived_cache$places
}

read_gazetteer <- function() {
  text <- unname(unlist(scenarios))
  text <- text[is.character(text)]
  found <- stringr::str_match_all(text, "((?:[A-Z][a-z']+|Bir)(?: (?:[A-Z][a-z']+|el|al|es|er))*) ([A-E]\\d{4})")
  found <- do.call(rbind, found)
  listed <- tibble(place = found[, 2], hex = found[, 3]) |>
    filter(!.data$place %in% c("Dump", "Group")) |>
    distinct(.data$place, .keep_all = TRUE)
  known <- tibble(place = locations$place, hexes = map(locations$hex, \(h) unlist(h)))
  known <- filter(known, lengths(.data$hexes) > 0, map_lgl(.data$hexes, \(h) all(nzchar(h))))
  bind_rows(known, tibble(place = listed$place, hexes = as.list(listed$hex))) |>
    distinct(.data$place, .keep_all = TRUE)
}

hexes_of <- function(place) {
  direct <- unlist(str_extract_all(place, "[A-E]\\d{4}"))
  if (length(direct) > 0) return(hex_id(direct))
  book <- gazetteer()
  spelled <- c(Agedabia = "Agadabia", `Giarabub oasis` = "Giarabub", `El Alamein` = "El Alamein", Timimi = "Tmimi")
  clean <- str_squish(str_remove(place, ",.*$"))
  clean <- str_remove(clean, " box$| oasis$")
  row <- match(clean, book$place)
  if (is.na(row) && clean %in% names(spelled)) row <- match(spelled[[clean]], book$place)
  if (is.na(row)) character() else hex_id(book$hexes[[row]])
}

boxes <- c("Tripoli", "Tripolitania", "Tunis", "Gabes", "Tunisia", "Italy", "Sicily", "Crete", "Malta", "Port Said", "Abu Seier", "Fayid",
           "Kabrit", "Ismailia", "Deversoir", "Off-map")

word_number <- function(x) {
  words <- c(one = 1, two = 2, three = 3, four = 4, five = 5, six = 6)
  if_else(x %in% names(words), unname(words[x]), suppressWarnings(as.numeric(x)))
}

#' Where a set-up entry may stand
#'
#' `setup_area()` reads the place of a set-up entry: one hex, a list of hexes the
#' units may be divided among (59.2), an off-map box, all hexes within a distance
#' of a place, a stretch between two places, a triangle, or whole maps.
#' `setup_hex_ok()` tells whether a hex lies in the area. Libya and Egypt are told
#' apart by the `region` of the map where it names them; without it maps A and B
#' are Libya, D and E Egypt, and on map C the hexes numbered up to 20 across are
#' Libya, which is where the set-ups of section 60 put the frontier posts.
#'
#' @param at The place as the set-up gives it.
#' @param hex Hex names or boxes.
#' @param map A map, used only for its regions.
#'
#' @returns `setup_area()` a list with `kind` and what the kind needs;
#'   `setup_hex_ok()` a logical vector.
#' @family scenarios
#' @export
#' @examples
#' setup_area("within one hex of El Agheila A1816, not east of it")$kind
#' setup_hex_ok("within one hex of El Agheila A1816, not east of it", c("A1815", "A1817", "A2020"))
#' setup_hex_ok("anywhere on map D or E", c("D3714", "C4807"))
setup_area <- function(at = "Tobruk C4807") {
  if (length(at) != 1 || is.na(at)) return(read_area(at))
  if (is.null(derived_cache$areas[[at]])) derived_cache$areas[[at]] <- read_area(at)
  derived_cache$areas[[at]]
}

read_area <- function(at) {
  if (is.na(at)) return(list(kind = "unknown"))
  bare <- str_squish(str_remove(at, ",? ?printed.*$"))
  if (str_detect(at, "^\\d{4}, printed without")) return(list(kind = "hex", hexes = hex_id(paste0("E", str_extract(at, "^\\d{4}")))))
  if (str_detect(at, "^printed [A-E]\\d{4}")) return(list(kind = "hex", hexes = hex_id(str_extract(at, "[A-E]\\d{4}"))))
  if (str_remove(bare, " box$") %in% boxes) return(list(kind = "box", hexes = str_remove(bare, " box$")))
  near <- str_match(at, "^within (\\w+) hex(?:es)? of ([^,]+)")
  if (!is.na(near[, 1])) {
    return(list(kind = "within", centre = hexes_of(near[, 3]), radius = word_number(near[, 2]), not_east = str_detect(at, "not east")))
  }
  if (str_detect(at, "triangle")) return(list(kind = "triangle", corners = map_chr(split_top(str_remove(at, "^.*triangle "), ","), \(p) hexes_of(p)[1])))
  between <- str_match(at, "between (.+?) and ([^,]+)")
  if (!is.na(between[, 1])) {
    apart <- word_number(str_match(at, "at least (\\w+) hex")[, 2])
    return(list(kind = "between", ends = c(hexes_of(between[, 2])[1], hexes_of(between[, 3])[1]), apart = coalesce(apart, 0)))
  }
  if (str_detect(at, "^attached to")) return(list(kind = "with", what = str_remove(at, "^attached to ")))
  if (str_detect(at, "^with any")) return(list(kind = "beside", nation = str_extract(at, "\\w+(?= unit)")))
  if (str_detect(at, "^(anywhere|map|maps)")) {
    letters <- unlist(str_extract_all(coalesce(str_extract(at, "maps? .*$"), ""), "\\b[A-E]\\b"))
    if (str_detect(at, "[A-E] to [A-E]")) letters <- LETTERS[match(letters[1], LETTERS):match(letters[2], LETTERS)]
    country <- if (str_detect(at, "Libya")) "Libya" else if (str_detect(at, "Egypt")) "Egypt" else NA_character_
    return(list(kind = "maps", maps = if (length(letters) == 0) LETTERS[1:5] else letters, country = country))
  }
  parts <- str_split_1(str_remove_all(bare, "^(about equally over|any) | hex$"), ", | and/or | and ")
  hexes <- unique(unlist(map(parts, hexes_of)))
  if (length(hexes) == 0) return(list(kind = "unknown"))
  list(kind = if (length(hexes) == 1) "hex" else "hexes", hexes = hexes)
}

in_country <- function(hex, country = "Libya", map = NULL) {
  printed <- map_hexes$region[match(hex, map_hexes$hex)]
  region <- if (is.null(map)) printed else coalesce(map$hexes$region[match(hex, map$hexes$hex)], printed)
  section <- str_sub(hex, 1, 1)
  across <- suppressWarnings(as.numeric(str_sub(hex, 4, 5)))
  up <- suppressWarnings(as.numeric(str_sub(hex, 2, 3)))
  guess <- case_when(hex %in% c("Tripoli", "Tripolitania") ~ "Libya", section %in% c("A", "B") ~ "Libya", section %in% c("D", "E") ~ "Egypt",
                     section == "C" & (across <= 20 | (up >= 42 & across <= 22)) ~ "Libya", section == "C" ~ "Egypt", .default = NA_character_)
  coalesce(if_else(region %in% c("Libya", "Egypt"), region, NA_character_), guess) == country
}

in_triangle <- function(hex, corners) {
  p <- hex_xy(hex)
  k <- hex_xy(corners)
  cross <- function(i, j) (k$x[j] - k$x[i]) * (p$y - k$y[i]) - (k$y[j] - k$y[i]) * (p$x - k$x[i])
  a <- cross(1, 2)
  b <- cross(2, 3)
  c <- cross(3, 1)
  (a >= 0 & b >= 0 & c >= 0) | (a <= 0 & b <= 0 & c <= 0)
}

#' @rdname setup_area
#' @export
setup_hex_ok <- function(at = "Tobruk C4807", hex = "C4807", map = NULL) {
  area <- if (is.list(at)) at else setup_area(at)
  real <- str_detect(hex, "^[A-E]\\d{4}$")
  hex <- hex_id(hex)
  switch(
    area$kind,
    hex = ,
    hexes = ,
    box = hex %in% area$hexes,
    within = real & map_lgl(hex, \(h) {
      if (!str_detect(h, "^[A-E]\\d{4}$")) return(FALSE)
      close <- any(map_dbl(area$centre, \(c) hex_distance(h, c)) <= area$radius)
      close && (!area$not_east || hex_xy(h)$x <= max(hex_xy(area$centre)$x))
    }),
    between = real & map_lgl(hex, \(h) {
      if (!str_detect(h, "^[A-E]\\d{4}$")) return(FALSE)
      hex_distance(h, area$ends[1]) + hex_distance(h, area$ends[2]) <= hex_distance(area$ends[1], area$ends[2]) + 2
    }),
    triangle = real & map_lgl(hex, \(h) str_detect(h, "^[A-E]\\d{4}$") && in_triangle(h, area$corners)),
    maps = (real & str_sub(hex, 1, 1) %in% area$maps | hex %in% c("Tripoli", "Tripolitania") & area$country %in% "Libya") &
      (is.na(area$country) | in_country(hex, area$country, map)),
    with = ,
    beside = real,
    rep(FALSE, length(hex))
  )
}
entry_units <- function(unit, side, at, turn, stage, used, keys) {
  bare <- str_squish(str_remove(unit, "\\s*\\((?!M\\)|L\\)).*$"))
  none <- list(ids = integer(), missing = character())
  if (str_detect(unit, "^all German land units")) {
    ids <- order_of_battle$unit_id[order_of_battle$nation == "German" & !order_of_battle$heading_only %in% TRUE & !is.na(order_of_battle$arrives_turn)]
    ids <- ids[arrived_by(ids, turn, stage - 1)]
    # 61.41: the first two companies of the Oasis battalion have hexes of their own.
    ids <- setdiff(ids, head(ids[str_detect(order_of_battle$name[match(ids, order_of_battle$unit_id)], "Oasis")], 2))
    return(list(ids = setdiff(ids, used), missing = character(), whole = TRUE))
  }
  if (str_detect(unit, "^all other unassigned German")) {
    loose <- order_of_battle$nation == "German" & !order_of_battle$heading_only %in% TRUE &
      order_of_battle$sheet %in% c("Non-Divisional Artillery Units", "Unassigned Anti-Air Units")
    ids <- order_of_battle$unit_id[loose]
    return(list(ids = setdiff(ids[arrived_by(ids, turn, stage)], used), missing = character(), whole = TRUE))
  }
  if (str_detect(bare, "^\\d+ CCNN Div$")) {
    ids <- order_of_battle$unit_id[order_of_battle$side == side & !order_of_battle$heading_only %in% TRUE &
                                     str_detect(order_of_battle$sheet, paste0("^", str_extract(bare, "^\\d+"), "(st|nd|rd|th) CCNN"))]
    ids <- unique(detail_row(ids))
    if (length(setdiff(ids, used)) > 0) return(list(ids = setdiff(ids, used), missing = character(), whole = TRUE))
  }
  if (str_detect(unit, "Oasis")) {
    all <- order_of_battle$unit_id[str_detect(order_of_battle$name, "Oasis Koy")]
    numbers <- as.numeric(unlist(str_extract_all(bare, "\\d+")))
    wanted <- if (length(numbers) > 0) all[numbers] else head(setdiff(all[arrived_by(all, turn, stage)], used), if (str_detect(unit, "four")) 4 else 1)
    return(list(ids = setdiff(wanted, used), missing = character(), whole = TRUE))
  }
  several <- str_match(bare, "^(.+) and (\\S+) (.+)$")
  if (!is.na(several[, 1]) && !str_detect(bare, "&")) {
    names <- paste(c(str_split_1(several[, 2], ", "), several[, 3]), several[, 4])
    found <- integer()
    for (one in names) found <- c(found, match_unit(one, side, type_code(unit), c(used, found), keys))
    if (!anyNA(found)) return(list(ids = found, missing = character()))
  }
  heading <- order_of_battle$name[order_of_battle$side == side & order_of_battle$heading_only %in% TRUE & keys == unit_key(bare)]
  ids <- setdiff(order_of_battle$unit_id[order_of_battle$side == side & !order_of_battle$details_on_other_sheet &
                                           (order_of_battle$parent %in% heading | str_detect(bare, " Garrison$") & str_starts(order_of_battle$name, stringr::fixed(paste0(bare, " "))))], used)
  if (length(ids) > 1) return(list(ids = ids, missing = character(), whole = TRUE, garrison = str_detect(bare, " Garrison$")))
  found <- coalesce(match_unit(bare, side, type_code(unit), used, keys),
                    order_of_battle$unit_id[match(paste(side, bare), paste(order_of_battle$side, order_of_battle$counter))])
  if (!is.na(found)) return(list(ids = found, missing = character(), garrison = str_detect(bare, " Garrison$")))
  if (str_detect(bare, "Garrison")) {
    town <- str_remove(bare, " Garrison$")
    hex <- hexes_of(at)
    sheet <- order_of_battle$side == side & !order_of_battle$heading_only %in% TRUE & !is.na(order_of_battle$stacking_points) &
      (str_detect(order_of_battle$sheet, paste0(town, ".*Garrison")) |
         (order_of_battle$sheet %in% "Minor Garrison Units" & length(hex) > 0 & str_detect(coalesce(order_of_battle$note, ""), paste0("garrison at (", paste(c(hex, "-"), collapse = "|"), ")"))))
    ids <- setdiff(order_of_battle$unit_id[sheet %in% TRUE], used)
    if (length(ids) > 0) return(list(ids = ids, missing = character(), whole = TRUE, garrison = TRUE))
  }
  list(ids = integer(), missing = bare)
}

item_units <- function(items, side, used, keys) {
  found <- integer()
  missing <- character()
  for (item in items) {
    clean <- item |>
      str_remove_all("\\[[^\\]]*\\]|\\((?!M\\)|L\\))[^\\)]*\\)") |>
      str_remove("( in (its|their) places?| for the .*|, which starts detached| which starts detached| of \\d+ .*)$") |>
      str_remove("^and ") |>
      str_squish()
    if (str_detect(clean, "^(all|its|so |which|printed|\\d+ .* at TOE|.* has \\d)") || clean == "") next
    several <- str_match(clean, "^(.+) and (\\S+) (.+)$")
    names <- if (str_detect(clean, "&")) {
      clean
    } else if (!is.na(several[, 1])) {
      paste(c(str_split_1(several[, 2], ", "), several[, 3]), several[, 4])
    } else {
      str_split_1(clean, " and ")
    }
    for (one in names) {
      id <- match_unit(one, side, NA_character_, c(used, found), keys)
      if (is.na(id)) missing <- c(missing, one) else found <- c(found, id)
    }
  }
  list(ids = found, missing = missing)
}

# The units of a list in a set-up entry with those below them. A formation in the list may carry a list of its own in brackets.
roster_units <- function(items, over, assigned, side, used, keys) {
  out <- list(ids = integer(), units = integer(), missing = character(), homes = tibble(unit = integer(), home = integer(), assigned = logical()))
  for (item in items) {
    found <- item_units(item, side, c(used, out$ids), keys)
    out$ids <- c(out$ids, found$ids)
    out$missing <- c(out$missing, found$missing)
    out$homes <- bind_rows(out$homes, tibble(unit = found$ids, home = rep(over, length(found$ids)), assigned = rep(assigned, length(found$ids))))
    below <- descendants(found$ids)
    inner <- str_match(item, "\\[(.*)\\]$")[, 2]
    if (length(found$ids) == 1 && length(below) > 1 && !is.na(inner)) {
      notation <- setup_notation(paste0(found$ids, " (", inner, ")"))
      parts <- split_top(inner, ";")
      lists <- map(parts[!str_detect(parts, "^(det|less|assg|att|consists of)\\b")], split_top, sep = ",")
      own <- roster_units(unlist(lists[lengths(lists) > 1]), found$ids, TRUE, side, found$ids, keys)
      more <- roster_units(notation$assg, found$ids, TRUE, side, found$ids, keys)
      with <- roster_units(notation$att, found$ids, FALSE, side, found$ids, keys)
      gone <- item_units(c(notation$less, notation$det), side, integer(), keys)
      below <- c(found$ids, setdiff(if (length(own$ids) > 0) own$units else below, c(found$ids, descendants(gone$ids))), more$units, with$units)
      out$homes <- bind_rows(out$homes, own$homes, more$homes, with$homes)
      out$missing <- c(out$missing, own$missing, more$missing, with$missing, gone$missing)
    }
    out$units <- unique(c(out$units, below))
  }
  out
}

# The place a set-up line names, as the version of the game in force prints it (version_overlays).
set_up_place <- function(group, side, line, printed) {
  places <- tab("set_up")
  places$at[match(set_up_key(group, side, line), places$key)] %|NA|% printed
}

set_up_key <- function(group, side, line) paste(group, side, line)

set_up_places <- function() {
  map(scenarios, \(group) {
    map(c("axis", "commonwealth"), \(side) {
      tibble(key = set_up_key(group$group, side, seq_along(group[[side]]$land)), at = map_chr(group[[side]]$land, \(entry) entry$at %||% NA_character_))
    }) |> list_rbind()
  }) |> list_rbind()
}

#' @rdname scenario_list
#' @export
scenario_setup <- function(name = "Graziani's Offensive", side = NULL) {
  group <- scenario_group(name)
  listed <- scenario_list()
  start <- listed[match(name, listed$name), ]
  keys <- oob_keys()
  lines <- map(c("axis", "commonwealth"), \(s) {
    imap(group[[s]]$land, \(entry, i) {
      at <- set_up_place(group$group, s, i, entry$at %||% NA_character_)
      zone <- setup_area(at)
      tibble(side = s, line = i, at = at, area = zone$kind, hex = if (zone$kind %in% c("hex", "box")) zone$hexes[1] else NA_character_,
             unit = unlist(entry$units), light = entry$first_line_trucks$light %||% 0, medium = entry$first_line_trucks$medium %||% 0,
             heavy = entry$first_line_trucks$heavy %||% 0)
    }) |> list_rbind()
  }) |>
    list_rbind()
  doubled <- str_detect(lines$unit, "printed twice")
  lines <- lines[!doubled, ]
  first <- !duplicated(paste(lines$side, lines$line))
  lines$light[!first] <- 0
  lines$medium[!first] <- 0
  lines$heavy[!first] <- 0
  n <- nrow(lines)
  main <- vector("list", n)
  missing <- vector("list", n)
  whole <- logical(n)
  garrison <- logical(n)
  used <- integer()
  for (i in seq_len(n)) {
    found <- entry_units(lines$unit[i], lines$side[i], lines$at[i], start$start_turn, start$start_stage, used, keys)
    main[[i]] <- found$ids
    missing[[i]] <- found$missing
    whole[i] <- isTRUE(found$whole)
    garrison[i] <- isTRUE(found$garrison)
    used <- c(used, found$ids)
  }
  mains <- unlist(main)
  inside <- vector("list", n)
  added <- vector("list", n)
  attached <- vector("list", n)
  apart <- vector("list", n)
  homes <- map(seq_len(n), \(i) tibble(unit = integer(), home = integer(), assigned = logical()))
  qualified <- logical(n)
  now <- rep(NA_integer_, n)
  for (i in seq_len(n)) {
    inside[[i]] <- integer()
    added[[i]] <- integer()
    attached[[i]] <- integer()
    apart[[i]] <- integer()
    if (length(main[[i]]) == 0 || whole[i]) next
    notation <- setup_notation(lines$unit[i])
    if (!is.na(notation$now)) now[i] <- if (notation$now == "independent") 0L else formation_named(notation$now, lines$side[i], keys)
    qualified[i] <- length(c(notation$det, notation$less, notation$assg, notation$att, notation$consists)) > 0
    own <- setdiff(descendants(main[[i]]), main[[i]])
    own <- own[arrived_by(own, start$start_turn, start$start_stage)]
    # 59.2: "HQ 70 Inf Div" without a list is the headquarters counter alone.
    if (str_detect(lines$unit[i], "^HQ ") && !qualified[i]) own <- integer()
    all <- own
    gone <- item_units(c(notation$det, notation$less), lines$side[i], integer(), keys)
    except <- stringr::str_subset(notation$det, "^all except ")
    if (length(except) > 0) {
      kept <- item_units(str_remove(except, "^all except "), lines$side[i], integer(), keys)
      named <- own[str_extract(keys[match(own, order_of_battle$unit_id)], "^[^ (]+") %in% str_to_lower(kept$missing)]
      own <- intersect(own, descendants(c(kept$ids, named)))
      if (length(named) == 0) gone$missing <- c(gone$missing, kept$missing)
    }
    roster <- roster_units(notation$consists, main[[i]][1], TRUE, lines$side[i], main[[i]], keys)
    if (length(notation$consists) > 0) {
      own <- setdiff(roster$units, main[[i]])
      gone$missing <- c(gone$missing, roster$missing)
    }
    own <- setdiff(own, descendants(gone$ids))
    more <- roster_units(notation$assg, main[[i]][1], TRUE, lines$side[i], main[[i]], keys)
    with <- roster_units(notation$att, main[[i]][1], FALSE, lines$side[i], c(main[[i]], more$ids), keys)
    homes[[i]] <- bind_rows(roster$homes, more$homes, with$homes)
    inside[[i]] <- own
    loose <- item_units(stringr::str_subset(notation$assg, "starts detached"), lines$side[i], main[[i]], keys)
    apart[[i]] <- c(setdiff(all, own), loose$ids)
    added[[i]] <- setdiff(c(more$units, with$units, intersect(own, roster$homes$unit)), mains)
    attached[[i]] <- setdiff(with$ids, mains)
    missing[[i]] <- c(missing[[i]], gone$missing, more$missing, with$missing)
  }
  claimed <- unlist(added)
  taken <- integer()
  units <- vector("list", n)
  for (i in seq_len(n)) {
    below <- intersect(setdiff(mains, main[[i]]), inside[[i]])
    implicit <- setdiff(inside[[i]], c(descendants(below), claimed, taken))
    explicit <- setdiff(added[[i]], taken)
    units[[i]] <- unique(c(main[[i]], implicit, explicit))
    taken <- c(taken, units[[i]])
  }
  out <- lines |>
    mutate(unit_id = map_int(main, \(m) if (length(m) == 0) NA_integer_ else m[1]), units = units, attached = attached, apart = apart,
           homes = homes, now = now, whole = whole,
           qualified = qualified, garrison = garrison, unresolved = map_chr(missing, \(m) paste(m, collapse = "; ")), .after = "unit") |>
    dplyr::relocate("light", "medium", "heavy", .after = dplyr::last_col())
  if (is.null(side)) out else filter(out, .data$side %in% .env$side)
}

tank_model <- function(model) {
  key <- str_to_lower(str_remove_all(model, "[^A-Za-z0-9]"))
  known <- c(mkvilight = "Mark VI Light", a9 = "A9 Cruiser", a10 = "A10 Cruiser", a13 = "A13 Cruiser", matilda = "Matilda Mk.II",
             valentine = "Valentine Mk.II", stuart = "Stuart M3", crusaderi = "Crusader Mk.I", crusaderii = "Crusader Mk.II",
             crusaderiii = "Crusader Mk.III", grant = "Grant M3", sherman = "Sherman", churchill = "Churchill II", scorpion = "Scorpion",
             pzii = "Pz II", pziiie = "Pz III E", pziiih = "Pz III H", pziiijspecial = "Pz III J (Special)", pzivd = "Pz IV D",
             pzive = "Pz IV E", pzivf2special = "Pz IV F2 (Special)", pzivf2 = "Pz IV F2 (Special)", m1340 = "M 13/40",
             m1340captured = "M 13/40", cv33 = "CV 33 (L3/35)", l6 = "L 6/40")
  unname(known[key])
}

model_nation <- function(model) weapons$nation[match(model, weapons$weapon)]

unit_cache <- new.env(parent = emptyenv())

cached_units <- function(ids, turn) {
  chosen <- active_rulings()
  key <- paste(turn, paste(names(chosen), unlist(chosen), collapse = ","))
  store <- unit_cache[[key]] %||% list(units = NULL, strength = NULL)
  fresh <- setdiff(ids, store$units$unit_id)
  if (length(fresh) > 0) {
    made <- suppressWarnings(add_units(game_new(example_map(), turn, 1, strict = FALSE), fresh, "Off-map"))
    store <- list(units = bind_rows(store$units, made$units), strength = bind_rows(store$strength, made$strength))
    assign(key, store, envir = unit_cache)
  }
  list(units = store$units[match(ids, store$units$unit_id), ], strength = store$strength[store$strength$unit_id %in% ids, ])
}

put_entry <- function(state, entry, hex, ids = entry$units[[1]]) {
  ids <- setdiff(ids, state$units$unit_id)
  if (length(ids) == 0) return(state)
  rows <- cached_units(ids, state$clock$turn)
  rows$units$hex <- hex_id(hex)
  state$units <- bind_rows(state$units, rows$units)
  state$strength <- bind_rows(state$strength, rows$strength)
  main <- entry$unit_id
  if (main %in% ids) state <- set_units(state, main, light = entry$light, medium = entry$medium, heavy = entry$heavy)
  if (state$options$setup_group %in% 2 && entry$side == "axis") {
    own <- filter(german_start_trucks(state$options$start, state$clock$turn), .data$unit_id %in% ids)
    at <- match(own$unit_id, state$units$unit_id)
    for (type in truck_types) state$units[[type]][at] <- state$units[[type]][at] + own[[type]]
  }
  joined <- intersect(entry$attached[[1]], ids)
  if (length(joined) > 0 && main %in% state$units$unit_id) state <- set_units(state, joined, attached_to = main)
  here <- state$units$unit_id[state$units$active & state$units$hex == hex_id(hex) & state$units$side == entry$side]
  state <- attach_at_start(state, here, unlist(state$setup$apart)) |>
    join_entry(entry)
  if (entry$garrison) state <- set_units(state, ids, garrison = hex_id(hex))
  if (state$options$setup_group %in% 2 && entry$side == "commonwealth" && str_detect(entry$at, "Alexandria|Cairo")) {
    state <- set_mark(state, ids, "held in base", 1, "game")
  }
  start_strengths(state, ids) |> settle_homes() |> assign_as_listed(entry)
}

# 62.31, 63.41: a set-up line may say that a unit is by now assigned to another formation, or independent.
assign_as_listed <- function(state, entry) {
  if (is.na(entry$now)) return(state)
  set_units(state, entry$unit_id, assigned_to = if (entry$now == 0) NA_integer_ else entry$now)
}

formation_named <- function(name, side, keys) {
  item_units(if (str_detect(name, " Div$")) name else paste(name, "Div"), side, integer(), keys)$ids[1]
}

set_tanks <- function(state, unit_id, models) {
  if (!unit_id %in% state$units$unit_id) return(state)
  models <- models[!is.na(tank_model(names(models)))]
  if (length(models) == 0) return(state)
  rows <- imap(models, \(toe, model) strength_of(tank_model(model), as.numeric(toe), model_nation(tank_model(model)), state$clock$turn)) |>
    list_rbind() |>
    mutate(unit_id = .env$unit_id, .before = 1)
  state$strength <- bind_rows(filter(state$strength, !(.data$unit_id == .env$unit_id & .data$class == "tank")), rows)
  set_units(state, unit_id, max_toe = max(unit_of(state, unit_id)$max_toe, sum(strength_in(state, unit_id)$toe)))
}

# 61.32, 61.41, 62.31, 62.32, 62.41, 62.42, 63.31, 63.32, 63.41 and 63.42: strengths that a set-up gives a unit in
# place of those of its unit sheet. Without a model the unit keeps the kind of points it has. The II/155 has none on its
# sheet, because it takes the place of the I/75 in November 1941.
start_toe <- tribble(
  ~group, ~name, ~model, ~toe,
  2, "60th Machinegun Bn", NA, 1,
  2, "42nd Artillery Regt", NA, 1,
  3, "Central India Horse", NA, 3,
  3, "2/15 Aus Inf Bn", NA, 4,
  3, "33rd Artillery Regt", NA, 6,
  3, "II/155 Artillery Bn", "10.5cm (K18) Medium Gun", 3,
  4, "II/155 Artillery Bn", "10.5cm (K18) Medium Gun", 3,
  4, "2nd New Zealand Cavalry", NA, 5,
  4, "2nd New Zealand Cavalry", "Stuart M3", 6,
  4, "11th Hussars", NA, 8,
  4, "3rd Ryl Horse Arty", "25-pounder Gun", 6,
  4, "2nd Derbyshire Yeomanry", NA, 6,
  4, "4th SA Armored Car Regt", NA, 7,
  4, "132nd Artillery Regt", "105/28 Gun", 3,
  4, "132nd Artillery Regt", "Heavy (90/53)", 2
)

listed_tanks <- function(group) {
  key <- paste("tanks", group$group)
  if (!is.null(derived_cache[[key]])) return(derived_cache[[key]])
  keys <- oob_keys()
  sheet <- c("II/5" = "II/5 Panzer Bn", "Queen's Bays" = "2nd Bays", "Nottingham Yeomanry (8/10)" = "Nottinghamshire Yeoman")
  listed <- map(c("axis", "commonwealth"), \(side) {
    tanks <- keep(group[[side]]$tanks, is.list)
    ids <- map_int(names(tanks), \(unit) match_unit(coalesce(unname(sheet[unit]), unit), side, NA_character_, integer(), keys))
    set_names(map(tanks, \(models) models[!is.na(tank_model(names(models)))]), ids)
  }) |>
    purrr::list_flatten()
  assign(key, listed, envir = derived_cache)
  listed
}

set_start_toe <- function(state, unit_id, models, toe) {
  me <- unit_of(state, unit_id)
  kept <- strength_in(state, unit_id)
  if (anyNA(models)) kept$toe <- c(toe[is.na(models)], rep(0, nrow(kept) - 1)) else kept <- kept[0, ]
  given <- !is.na(models)
  added <- map2(models[given], toe[given], \(model, n) strength_of(model, n, me$nation, state$clock$turn)) |>
    list_rbind()
  if (nrow(added) > 0) added <- mutate(added, unit_id = .env$unit_id, .before = 1)
  rows <- filter(bind_rows(kept, added), .data$toe > 0)
  state$strength <- bind_rows(filter(state$strength, .data$unit_id != .env$unit_id), rows)
  set_units(state, unit_id, max_toe = max(me$max_toe, sum(toe)))
}

# The strengths of a set-up go to the units `ids` as they are placed, by the scenario or later by place_setup().
start_strengths <- function(state, ids = state$units$unit_id) {
  number <- state$options$setup_group
  if (is.null(number)) return(state)
  id_of <- \(name) order_of_battle$unit_id[match(name, order_of_battle$name)]
  listed <- listed_tanks(scenario_group(state$options$scenario))
  if (number == 4 && id_of("9th Aus Div Cavalry Regt") %in% ids) {
    # 63.32: a tank battalion here.
    state$strength <- filter(state$strength, .data$unit_id != id_of("9th Aus Div Cavalry Regt"))
  }
  for (id in intersect(names(listed), ids)) state <- set_tanks(state, as.integer(id), listed[[id]])
  given <- filter(start_toe, .data$group == .env$number, id_of(.data$name) %in% ids)
  for (name in unique(given$name)) state <- set_start_toe(state, id_of(name), given$model[given$name == name], given$toe[given$name == name])
  absent <- c(`2` = "^(I|II|III)/8[56] Infantry Bn$", `4` = "^I/75 Artillery Bn$")[as.character(number)]
  if (!is.na(absent)) {
    lost <- intersect(order_of_battle$unit_id[str_detect(order_of_battle$name, absent)], ids)
    state$units <- filter(state$units, !.data$unit_id %in% lost)
    state$strength <- filter(state$strength, !.data$unit_id %in% lost)
  }
  if (number == 2) {
    # 61.32, 61.38: the tanks of the 7th Armored Division; 6 RTR is with the 3rd Armored Brigade and has tanks of its own.
    armored <- setdiff(descendants(id_of("7th Armored Div HQ")), as.integer(names(listed)))
    tanks <- filter(state$units, .data$unit_id %in% intersect(armored, ids), .data$category == "tank")
    for (id in tanks$unit_id) {
      rows <- which(state$strength$unit_id == id & state$strength$class == "tank")
      if (length(rows) == 0) next
      state$vehicles <- bind_rows(state$vehicles, tibble(hex = unit_of(state, id)$hex, nation = "Commonwealth", model = state$strength$model[rows],
                                                         status = "broken down", toe = state$strength$toe[rows], towed_stage = FALSE, towed_phase = FALSE))
      state <- set_mark(state, id, "tanks to repair", sum(state$strength$toe[rows]), "game")
      state$strength$toe[rows] <- 0
    }
  }
  if (number == 3) {
    for (id in intersect(id_of(c("III(M) Tank Bn", "LII(M) Tank Bn")), ids)) state <- set_units(state, id, light = 2, medium = 6)
  }
  if (number == 4) {
    foot <- filter(state$units, .data$unit_id %in% ids, .data$side == "axis", .data$category == "infantry")$unit_id
    rows <- which(state$strength$unit_id %in% foot & state$strength$class == "infantry")
    kind <- match(state$strength$unit_id[rows], order_of_battle$unit_id)
    chart <- match(paste(order_of_battle$nation, order_of_battle$id_code)[kind], paste(unit_types$nation, unit_types$id_code))
    state$strength$toe[rows] <- reduced_toe(unit_types$max_toe[chart])
    if (id_of("9th Aus Div Cavalry Regt") %in% ids) state <- set_units(state, id_of("9th Aus Div Cavalry Regt"), category = "tank")
    if (id_of("3rd Ryl Horse Arty") %in% ids) state <- set_units(state, id_of("3rd Ryl Horse Arty"), category = "artillery")
    if (id_of("8th Hussars") %in% ids) state <- set_units(state, id_of("8th Hussars"), max_toe = 10)
    if (id_of("4th SA Armored Car Regt") %in% ids) state <- set_units(state, id_of("4th SA Armored Car Regt"), max_toe = 8)
  }
  state
}

start_wrecks <- function(state, group) {
  for (side in c("axis", "commonwealth")) {
    parked <- group[[side]]$broken_down
    for (place in setdiff(names(parked), "note")) {
      hex <- c(hexes_of(place), place)[1]
      for (listed in names(parked[[place]])) {
        type <- tank_model(listed)
        if (is.na(type)) next
        state$vehicles <- bind_rows(state$vehicles, tibble(hex = hex, nation = if (side == "axis") model_nation(type) else "Commonwealth",
                                                           model = type, status = "broken down", toe = as.numeric(parked[[place]][[listed]]),
                                                           towed_stage = FALSE, towed_phase = FALSE))
      }
    }
  }
  state
}

place_supply <- function(state, side, hex, entry, logistics) {
  if (logistics) return(add_dump(state, hex, side, entry$ammo %||% 0, entry$fuel %||% 0, entry$stores %||% 0, entry$water %||% 0))
  reduce(seq_len(entry$supply_units %||% 1), \(state, i) {
    new_supply_unit(state, hex, side, "supply unit", entry$ammo_each %||% 0, entry$fuel_each %||% 0)
  }, .init = state)
}

start_supplies <- function(state, group) {
  logistics <- state$options$logistics
  for (side in c("axis", "commonwealth")) {
    listed <- if (logistics) group[[side]]$supply$dumps else group[[side]]$abstract_supply$units
    if (!is.list(listed)) next
    for (entry in listed) {
      area <- setup_area(entry$at %||% NA_character_)
      if (!area$kind %in% c("hex", "hexes", "box") || str_detect(entry$at, "^(Dump|Group|map|other|front line)")) next
      state <- place_supply(state, side, area$hexes[1], entry, logistics)
    }
  }
  for (hex in c(hexes_of("Alexandria"), hexes_of("Cairo"))) {
    state <- add_dump(state, hex, "commonwealth", Inf, Inf, Inf, Inf)
  }
  state
}

#' @rdname scenario_list
#' @export
scenario_game <- function(name = "Graziani's Offensive", map = example_map(), logistics = FALSE, air = FALSE, strict = TRUE, rulings = list(), version = "spi-1979") {
  listed <- scenario_list()
  row <- match(name, listed$name)
  group <- scenario_group(name)
  state <- game_new(map, listed$start_turn[row], listed$start_stage[row], logistics, air, strict, version)
  state <- do.call(set_rulings, c(list(state), rulings))
  local_rulings(state)
  setup <- scenario_setup(name)
  state$options$scenario <- name
  state$options$group <- listed$group[row]
  state$options$setup_group <- group$group
  state$options$start <- c(listed$start_turn[row], listed$start_stage[row])
  state$options$end <- c(listed$end_turn[row], listed$end_stage[row])
  setup$placed <- FALSE
  cached_units(unique(unlist(setup$units)), state$clock$turn)
  for (i in which(setup$area %in% c("hex", "box") & lengths(setup$units) > 0)) {
    state <- put_entry(state, setup[i, ], setup$hex[i])
    setup$placed[i] <- TRUE
  }
  state$setup <- setup
  state <- start_raiders(state) |> start_squadrons() |> start_wrecks(group)
  state <- start_supplies(state, group) |> start_prisoners(group) |> start_autoblinda(group)
  state <- start_works(state, group) |> start_facility_supplies(group)
  state <- start_fleet(state) |> start_coastal_ships()
  state$setup_pools <- setup_pool_table(group, logistics, air)
  state <- set_mark(state, "game", "setup open", 1, "segment")
  state <- start_air(state, group)
  state <- note(state, listed$case[row], name, " is set up: ", sum(setup$placed), " of ", nrow(setup), " entries placed")
  apply_scenario_initiative(state)
}

# 61.43: the first line trucks of the German units that came before play begins are those of the reinforcement track.
german_start_trucks <- function(start, turn) {
  keep_recent("german trucks", list(start, turn), \() {
    arrived <- filter(reinforcements, .data$action == "arrive", .data$nation == "German", 3 * .data$turn + .data$stage <= 3 * .env$start[1] + .env$start[2])
    dates <- filter(arrival_dates(), .data$nation == "German")
    map(which(map_lgl(arrived$trucks, \(t) sum(unlist(t)) > 0)), \(i) {
      ids <- dates$unit_id[dates$arrives_turn %in% arrived$turn[i] & dates$arrives_stage %in% arrived$stage[i]]
      if (length(ids) == 0) return(NULL)
      rows <- cached_units(ids, turn)
      points <- map_dbl(set_names(truck_types), \(type) as.numeric(arrived$trucks[[i]][[type]] %||% 0))
      given <- hand_out_trucks(list(units = mutate(rows$units, light = 0, medium = 0, heavy = 0), strength = rows$strength), rows$units$unit_id, points)
      select(given$units, all_of(c("unit_id", truck_types)))
    }) |> list_rbind()
  })
}

# 61.36, note: the Commonwealth holds ten Italian prisoner points in a camp at Benghazi with one guard point.
start_prisoners <- function(state, group) {
  if (group$group != 2) return(state)
  camp <- port_hexes("Benghazi")[1]
  limits <- prisoner_limits()
  guard <- bind_rows(strength_of()[0, ], tibble(model = "guard", class = "infantry", toe = 1, close_assault_attack = limits$guard_attack,
                                                close_assault_defense = limits$guard_defence, cpa = limits$guard_cpa))
  state$prisoners <- bind_rows(state$prisoners, tibble(hex = camp, side = "commonwealth", nation = "Italian", points = 10, guards = 1))
  add_custom_unit(state, "Guards 1", "Commonwealth", camp, guard, "infantry", 0) |>
    note("61.36", "10 Italian prisoner points start under guard in ", camp)
}

# 60.31, note: two points of Autoblinda 40 start in Tobruk as trained replacement points, or with any two Axis units.
start_autoblinda <- function(state, group) {
  if (group$group != 1) return(state)
  tobruk <- port_hexes("Tobruk")[1]
  for (i in 1:2) {
    state <- add_custom_unit(state, paste("Autoblinda 40 point", i), "Italian", tobruk, strength_of("ww", 1, "Italian"), "replacement", 0, basic_morale = -3)
    state <- set_units(state, tail(state$units$unit_id, 1), training = training_stages("recce"))
  }
  note(state, "60.31", "2 Autoblinda 40 points start in Tobruk")
}

is_autoblinda <- function(me) str_starts(me$name, "Autoblinda 40 point")

# 61.31: "one LRDG unit" is a raider that starts formed, not a unit of the order of battle.
start_raiders <- function(state) {
  for (i in which(str_detect(state$setup$unit, "LRDG") & !is.na(state$setup$hex))) {
    line <- state$setup[i, ]
    state <- add_custom_unit(state, "LRDG 1", "Commonwealth", line$hex, strength_of()[0, ], "raider", 0) |>
      set_mark("LRDG 1", "on map", 1, "game") |>
      note("61.31", "LRDG 1 starts in ", line$hex)
    state$setup$placed[i] <- TRUE
    state$setup$unresolved[i] <- ""
  }
  state
}

# Errata sheet 1979 to 61.41, 62.31, 62.41, 63.31 and 63.41: where the delivery and recovery squadrons start.
start_squadrons <- function(state) {
  set <- as.character(state$options$setup_group)
  german <- c(`2` = "Tripoli", `3` = hexes_of("Benghazi")[1], `4` = hexes_of("Benghazi")[1])[set]
  british <- c(`3` = hexes_of("Cairo")[1], `4` = hexes_of("Cairo")[1])[set]
  squads <- split(delivery_squadrons, delivery_squadrons$nation)
  if (!is.na(german)) state <- add_squadrons(state, squads$German, unname(german))
  if (!is.na(british)) state <- add_squadrons(state, squads$Commonwealth, unname(british))
  state
}

#' Strength changes of the scenarios
#'
#' `reduced_toe()` cuts strength points to a fraction and rounds up, as 63.41 does
#' with the Axis infantry at El Alamein; a game takes the fraction of the maximum
#' on the chart of unit characteristics. `alamein_upgrades()` gives what the
#' Commonwealth (63.31) and the Axis (63.48) may change before play without
#' spending replacement points: 6-pounder points for infantry battalions by their
#' capability point allowance, the share of anti-tank units that may change guns,
#' and the fixed strengths of the Axis units named. `infantry_six_pounders()` gives
#' the 6-pounder points an infantry battalion adds under 63.31: one for a battalion
#' on foot, with an allowance of 10 or less, and two for a motorized one.
#' `upgrade_share()` counts the units of such a share, rounded up.
#' `upgrade_at_start()` makes the change of one unit in a game of The Last Chance
#' or The Long Retreat before play begins, as often as the case allows it. The
#' artillery of 63.31 is read as every unit with such guns, because only
#' anti-tank regiments of the set-up have 18-pounders (open point F208).
#'
#' @inheritSection game_actions Units out of play
#' @param toe Strength points.
#' @param fraction Fraction kept.
#' @param side `"commonwealth"` or `"axis"`.
#' @param cpa Capability point allowance of an infantry battalion.
#' @param units Number of units.
#' @param percent Share that may change.
#' @param state A game that is being set up.
#' @param unit Unit number or name.
#'
#' @returns Numbers; `alamein_upgrades()` a tibble, `upgrade_at_start()` a game.
#' @family scenarios
#' @export
#' @examples
#' reduced_toe(c(6, 7, 10))
#' infantry_six_pounders(c(10, 20))
#' upgrade_share(11)
#' alamein_upgrades("axis")
#' # scenario_game() on the printed map takes more than five seconds
#' game <- scenario_game("The Last Chance", printed_map()) |>
#'   upgrade_at_start("605th SP Panzerjaeger Bn")
#' game_log(game, 1)
reduced_toe <- function(toe = 6, fraction = 2 / 3) ceiling(toe * fraction - 1e-9)

#' @rdname reduced_toe
#' @export
infantry_six_pounders <- function(cpa = 10) if_else(cpa > 10, 2, 1)

#' @rdname reduced_toe
#' @export
upgrade_share <- function(units = 10, percent = 40) ceiling(units * percent / 100 - 1e-9)

#' @rdname reduced_toe
#' @export
alamein_upgrades <- function(side = "commonwealth") {
  if (side == "commonwealth") {
    return(tribble(
      ~case, ~unit, ~change, ~toe,
      "63.31", "infantry battalion on foot", "add 6-pounder anti-tank guns", 1,
      "63.31", "motorized infantry battalion", "add 6-pounder anti-tank guns", 2,
      "63.31", "40% of the anti-tank units, rounded up", "2-pounders become 6-pounders", NA,
      "63.31", "armored car units", "upgrade as by replacement, free", NA,
      "63.31", "artillery with 18-pounders or 18/25-pounders", "become 25-pounders", NA
    ))
  }
  tribble(
    ~case, ~unit, ~change, ~toe,
    "63.48", "armored car and armored recce units", "upgrade as by replacement, free", NA,
    "63.48", "two of the Pistoia, Pavia, Bologna and Brescia divisions", "90mm anti-aircraft guns for the 75mm ones", 2,
    "63.48", "605th SP Panzerjaeger Bn", "Marder self-propelled anti-tank guns", 6,
    "63.48", "anti-tank guns of 15th and 21st Panzer", "3.7cm become 5cm", NA,
    "63.48", "5cm guns of 15th and 21st Panzer and 90th Light", "become 7.62cm Pak (R)", NA,
    "63.48", "four Italian headquarters of brigade size", "anti-tank battery of Italian guns", 4,
    "63.48", "two German headquarters of brigade size", "anti-tank battery of 2.8cm guns", 4,
    "63.48", "divisional Italian artillery", "75/27 for the 75/18", NA,
    "63.48", "self-propelled artillery of Littorio and Ariete", "Semovente 75/18", 4,
    "63.48", "III/220 and IV/220 Artillery Bn", "15cm K18 and 15cm sFH18, each", 3,
    "63.48", "coastal battalions 149, 526 and 533", "15cm sIG33, 17cm K18, 21cm Mrs18", 3
  )
}

#' @rdname reduced_toe
#' @export
upgrade_at_start <- function(state, unit) {
  local_rulings(state)
  me <- unit_in_play(state, unit)
  require_rule(setup_is_open(state) && state$options$group %in% 4, "63.31", "Units change their guns without replacement points before play begins, in The Last Chance and The Long Retreat.")
  case <- if (me$side == "commonwealth") "63.31" else "63.48"
  change <- start_upgrade(state, me)
  require_rule(!is.null(change), case, paste(me$name, "is not a unit that the case names."))
  require_rule(get_mark(state, me$unit_id, "upgraded at start") == 0, case, paste(me$name, "has been changed."))
  require_rule(get_mark(state, me$side, paste("start upgrade", change$kind)) < change$most, case, paste("No more than", change$most, "units may change:", change$kind))
  state$strength <- bind_rows(state$strength[state$strength$unit_id != me$unit_id, ], mutate(change$strength, unit_id = me$unit_id))
  state |>
    set_mark(me$unit_id, "upgraded at start", 1, "game") |>
    add_count(me$side, paste("start upgrade", change$kind), 1, "game") |>
    note(case, me$name, " starts with ", paste(change$strength$toe, change$strength$model, collapse = ", "))
}

start_upgrade <- function(state, me) {
  own <- strength_in(state, me$unit_id)
  own <- own[own$toe > 0, ]
  turn <- state$clock$turn
  division <- if (is.na(me$assigned_to)) NA_character_ else division_name(state, me)
  guns <- function(model, toe) bind_rows(map2(model, toe, \(m, n) strength_of(m, n, me$nation, turn)))
  swap <- function(from, to) bind_rows(own[!own$model %in% from, ], guns(to, sum(own$toe[own$model %in% from])))
  change <- function(kind, strength, most = Inf) list(kind = kind, strength = strength, most = most)
  if (me$category == "recce") return(start_recce(state, me, own, change))
  if (me$side == "commonwealth") {
    if (me$category == "infantry" && me$stacking >= 1) {
      cpa <- unit_types$cpa[unit_types$nation == me$nation & unit_types$id_code %in% me$id_code]
      if (length(cpa) == 0) return(NULL)
      return(change("6-pounders for infantry", bind_rows(own, guns("6-pounder", infantry_six_pounders(cpa[1])))))
    }
    if (me$category == "anti-tank" && "2-pounder" %in% own$model) {
      regiments <- sum(state$units$active & state$units$side == me$side & state$units$category == "anti-tank")
      return(change("6-pounders for anti-tank units", swap("2-pounder", "6-pounder"), upgrade_share(regiments)))
    }
    old <- c("18-pounder Gun", "18/25-pounder Gun")
    if (any(old %in% own$model) && (me$category == "artillery" || ruling("F208") == "A")) return(change("25-pounders", swap(old, "25-pounder Gun")))
    return(NULL)
  }
  if (me$headquarters) {
    if (!infantry_headquarters(state, me) || any(own$class == "anti-tank")) return(NULL)
    if (me$nation == "Italian") return(change("Italian headquarters batteries", bind_rows(own, guns("47/32 Mod. 37", 4)), 4))
    return(change("German headquarters batteries", bind_rows(own, guns("2.8cm s.Pz.B.41 or 28/20 Pak", 4)), 2))
  }
  if (me$nation == "Italian" && me$category == "artillery") {
    if ("75/18 SP Gun (Semovente)" %in% own$model && str_detect(division, "Littorio|Ariete")) return(change("Semovente", guns("75/18 SP Gun (Semovente)", 4)))
    if (is.na(division)) return(NULL)
    old <- "Heavy (75/46 Mod. 34)"
    if (old %in% own$model && str_detect(division, "Pistoia|Pavia|Bologna|Brescia") && get_mark(state, "axis", "start upgrade 90mm guns") < 2) {
      own <- bind_rows(own[own$model != old, ], guns("Heavy (90/53)", 2))
      if ("75/18 Gun-Howitzer" %in% own$model) own <- swap("75/18 Gun-Howitzer", "75/27 Gun")
      return(change("90mm guns", own, 2))
    }
    if ("75/18 Gun-Howitzer" %in% own$model) return(change("75/27 guns", swap("75/18 Gun-Howitzer", "75/27 Gun")))
    return(NULL)
  }
  if (str_detect(me$name, "^605th SP")) return(change("Marder", guns("Marder III (SP)", 6)))
  if (me$category == "anti-tank" && str_detect(division %|NA|% "", "15th Panzer|21st Panzer|90th Light")) {
    small <- if (str_detect(division, "Panzer")) sum(own$toe[own$model == "3.7cm Pak 35/36"]) else 0
    medium <- sum(own$toe[own$model == "5cm Pak 38"])
    if (small + medium == 0) return(NULL)
    rest <- own[!own$model %in% c(if (small > 0) "3.7cm Pak 35/36", "5cm Pak 38"), ]
    return(change("German anti-tank guns", bind_rows(rest, if (small > 0) guns("5cm Pak 38", small), if (medium > 0) guns("7.62cm Pak(R)", medium))))
  }
  if (str_detect(me$name, "^(III|IV)/220 Artillery")) return(change("220th Artillery", guns(c("15cm (K18) Gun", "15cm (sFH18) Medium Field Howitzer"), c(3, 3))))
  coastal <- c(`149` = "15cm (sIG33) Medium Infantry Gun", `526` = "17cm (K18) Gun", `533` = "21cm (Mrs18) Howitzer")[str_extract(me$name, "^(149|526|533)(?= Coastal)")]
  if (!is.na(coastal)) return(change("coastal artillery", guns(unname(coastal), 3)))
  NULL
}

start_recce <- function(state, me, own, change) {
  if (me$side == "commonwealth" && rebuild_line(state, me) != "armored car") return(NULL)
  tank <- upgrade_recce(me$nation)$points[[1]]
  vehicles <- own$class %in% c("recce", "tank")
  parent <- state$units[match(me$assigned_to, state$units$unit_id), ]
  infantry <- me$nation == "Commonwealth" && parent$stacking %in% 5:9 && !str_detect(parent$name %|NA|% "", "(?i)armou?r")
  fits <- any(vehicles) && !is.na(me$id_code) && any(map_lgl(tank, \(model) recce_upgrade_ok(me$nation, me$id_code, min(coalesce(own$anti_armor[vehicles], 0)), model, infantry, state$clock$turn)))
  if (!fits) return(NULL)
  own$anti_armor[vehicles] <- 1
  own$close_assault_attack[vehicles] <- 3
  if (sum(own$toe) < me$max_toe) own$toe[which(vehicles)[1]] <- own$toe[which(vehicles)[1]] + 1
  change("reconnaissance units", own)
}

division_name <- function(state, me) {
  while (!is.na(me$assigned_to) && me$assigned_to %in% state$units$unit_id) {
    me <- unit_of(state, me$assigned_to)
    if (me$stacking >= 3 && str_detect(me$name, "Div")) return(me$name)
  }
  NA_character_
}

#' Conditions at the start of a scenario
#'
#' `scenario_conditions()` lists what stands on the map when a scenario begins:
#' where the railroad and the pipeline end, which roads are built, the levels of
#' the ports, fortifications, minefields and repair facilities (60.33, 60.44, 60.5,
#' 60.7, 61.33, 61.36, 61.6, 62.33, 62.43, 62.5, 63.33, 63.35, 63.45, 63.71, 63.72,
#' 63.73, 63.74, 63.75). [scenario_game()] builds those with a hex; routes belong
#' to the map and are opened, or for 63.72 destroyed, on the map given. The level of Tobruk in the first two groups is
#' ruling F69.
#'
#' @param name Name of a scenario.
#'
#' @returns A tibble with `case`, `what`, `side`, `where` and `value`.
#' @family scenarios
#' @export
#' @examples
#' scenario_conditions("Operation Crusader")
scenario_conditions <- function(name = "Graziani's Offensive") {
  group <- scenario_group(name)
  number <- group$group
  facts <- switch(
    as.character(number),
    `1` = tribble(
      ~case, ~what, ~side, ~where, ~value,
      "60.7", "railroad ends", NA, "D3714", NA,
      "60.7", "pipeline", NA, "railroad hexes only", NA,
      "60.7", "minefields", NA, "none", 0,
      "60.7", "fortifications", NA, "none", 0
    ),
    `2` = tribble(
      ~case, ~what, ~side, ~where, ~value,
      "61.6", "railroad ends", NA, "D3714", NA,
      "61.6", "pipeline", NA, "railroad hexes only", NA,
      "61.6", "minefields", NA, "none", 0,
      "61.6", "roads built", NA, "Sollum C4021 to Sidi Barrani C4131 and the net round Tobruk", NA,
      "61.6", "fortifications to place", "commonwealth", "within two hexes of Tobruk", 4
    ),
    `3` = tribble(
      ~case, ~what, ~side, ~where, ~value,
      "62.5", "minefields", NA, "none", 0,
      "62.5", "fortification", "axis", "adjacent to Bardia C4321", 1,
      "62.5", "fortification", "commonwealth", "adjacent to Tobruk C4807", 2,
      "62.5", "railroad ends", NA, "C3430", NA,
      "62.5", "pipeline ends", NA, "C3029", NA,
      "62.5", "roads built", NA, "all, the Siwa track only to D2001", NA
    ),
    `4` = tribble(
      ~case, ~what, ~side, ~where, ~value,
      "63.71", "roads built", NA, "all", NA,
      "63.72", "railroad", NA, "all built; destroyed in the three hexes west of El Alamein E3002", NA,
      "63.73", "pipeline", NA, "railroad hexes only; Axis water from Tobruk, Commonwealth water from Alexandria", NA,
      "63.75", "fortification", "axis", "adjacent to Tobruk C4807", 1,
      "63.75", "fortifications to place", "axis", "adjacent to Bardia C4321", 3
    )
  )
  ports <- setdiff(names(charts[["55.3"]]$rows), "all others")
  harbours <- tibble(case = c("60.7", "61.6", "62.5", "63.74")[number], what = "port level", side = NA_character_, where = ports,
                     value = map_dbl(ports, \(p) starting_port_level(p, number)))
  shops <- map(c("axis", "commonwealth"), \(side) {
    listed <- group[[side]]$repair_facilities
    tibble(case = c("60.33", "61.36", "62.5", "63.45")[number], what = "repair facility", side = side,
           where = c(unlist(listed$major), unlist(listed$temporary)), value = rep(c(2, 1), c(length(listed$major), length(listed$temporary))))
  }) |> list_rbind()
  if (number == 1) shops$case[shops$side == "commonwealth"] <- "60.44"
  if (number == 4) shops$case[shops$side == "commonwealth"] <- "63.35"
  bind_rows(mutate(facts, side = as.character(.data$side), value = as.numeric(.data$value)), harbours, shops)
}

air_facility_list <- function(group) {
  kinds <- c(airfields = "airfield", landing_strips = "landing strip", flying_boat_basins = "flying boat basin", alighting_areas = "alighting area")
  read <- function(listed, side) {
    imap(kinds, \(kind, key) {
      names <- unlist(listed[[key]])
      if (length(names) == 0) return(tibble(kind = character(), name = character(), hex = character(), side = character(), off_map = logical()))
      tibble(kind = kind, name = names, hex = str_extract(names, "(?<!\\()[A-E]\\d{4}(?!\\))"), side = side, off_map = str_detect(names, "off-map"))
    }) |> list_rbind()
  }
  if (!is.null(group$air_facilities)) {
    both <- read(group$air_facilities, NA_character_)
    return(mutate(both, side = if_else(is.na(.data$hex), NA_character_, if_else(in_country(coalesce(.data$hex, "E0000"), "Egypt"), "commonwealth", "axis"))))
  }
  bind_rows(read(group$axis$air_facilities, "axis"), read(group$commonwealth$air_facilities, "commonwealth"))
}

add_work <- function(state, hex, kind, level, side, max_level = level) {
  state$works <- bind_rows(state$works, tibble(hex = hex_id(hex), kind = kind, level = level, max_level = max_level, side = side))
  state
}

start_routes <- function(state) {
  number <- state$options$setup_group
  routes <- state$map$routes
  low <- pmin(str_sub(routes$from, 2, 3), str_sub(routes$to, 2, 3))
  sheet_c <- str_sub(routes$from, 1, 1) == "C"
  west <- pmin(hex_xy(routes$from)$x, hex_xy(routes$to)$x)
  road <- routes$type == "road" & routes$state == "unbuilt"
  rail <- routes$type == "railroad" & routes$state == "unbuilt"
  built <- switch(number, rep(FALSE, nrow(routes)), road & sheet_c & low >= "38", (road & low >= "20") | (rail & west >= hex_xy("C3430")$x), road | rail)
  state$map$routes$state[built] <- "open"
  if (number == 3) for (hex in c("C3330", "C3229", "C3130", "C3029")) state <- add_work(state, hex, "pipeline", 1, "commonwealth")
  if (number == 4) for (hex in c("E3001", "E3101", "D3133")) state <- add_work(state, hex, "destroyed railroad", 0, NA_character_, 1)
  state
}

start_works <- function(state, group) {
  state <- start_routes(state)
  facts <- scenario_conditions(state$options$scenario)
  harbours <- filter(facts, .data$what == "port level")
  full <- map_dbl(harbours$where, \(p) port_spec(p)$level)
  state$ports <- tibble(port = harbours$where, level = harbours$value, blocked = pmax(0, full - harbours$value), bombed = FALSE)
  shops <- filter(facts, .data$what == "repair facility")
  for (i in seq_len(nrow(shops))) {
    hex <- hexes_of(shops$where[i])
    if (length(hex) > 0) state <- add_work(state, hex[1], paste(c("temporary", "major")[shops$value[i]], "repair facility"), shops$value[i], shops$side[i])
  }
  forts <- filter(facts, .data$what == "fortification")
  for (i in seq_len(nrow(forts))) {
    centre <- str_extract(forts$where[i], "[A-E]\\d{4}")
    around <- hex_neighbours(centre)
    if (centre %in% state$map$hexes$hex) around <- intersect(around, state$map$hexes$hex)
    for (hex in around) state <- add_work(state, hex, "fortification", forts$value[i], forts$side[i])
  }
  fields <- air_facility_list(group)
  fields <- filter(fields, !is.na(.data$hex), !.data$off_map, !is.na(.data$side), !str_starts(.data$name, "any "))
  top <- facility_capacity(fields$kind)
  for (i in seq_len(nrow(fields))) state <- add_work(state, fields$hex[i], fields$kind[i], top[i], fields$side[i])
  state
}

pool_row <- function(side, pool, kind, case, area = NA_character_, real = 0, dummy = 0, amounts = NULL, trucks = NULL, max_pct = NA, min_pct = NA,
                     min_each = NA, away = NA, special = NA_character_, level = NA, together = 1, per_hex = Inf) {
  pick <- function(x, key) as.numeric(x[[key]] %||% 0)
  tibble(side = side, pool = pool, kind = kind, case = case, area = area, real = real, dummy = dummy,
         ammunition = pick(amounts, "ammo"), fuel = pick(amounts, "fuel"), stores = pick(amounts, "stores"), water = pick(amounts, "water"),
         light = pick(trucks, "light"), medium = pick(trucks, "medium"), heavy = pick(trucks, "heavy"), max_pct = as.numeric(max_pct),
         min_pct = as.numeric(min_pct), min_each = as.numeric(min_each), away = as.numeric(away), special = as.character(special), level = as.numeric(level),
         together = as.numeric(together), per_hex = as.numeric(per_hex))
}

# 63.82, F75: the print lets the supply units called other dumps go anywhere on maps A to D and those called map D
# dumps on maps A to C (A); under B the two labels are read as swapped. The numbers and the footnote stay with their row.
retreat_dump_label <- function(label) {
  labels <- c(`other dumps` = "map D dumps", `map D dumps` = "other dumps")
  if (ruling("F75") == "B") labels[[label]] else label
}

# 60.51, 61.72, 62.62, 63.82: the supply units and dummies that the players place themselves, and with the air game those at air facilities.
supply_unit_pools <- function(group, air = TRUE) {
  units <- function(side, i) group[[side]]$abstract_supply$units[[i]]
  row <- function(side, pool, entry, area, case, dummy = 0, kind = "supply unit", ...) {
    pool_row(side, pool, kind, case, area, real = entry$supply_units %||% 0, dummy = dummy,
             amounts = list(ammo = entry$ammo_each, fuel = entry$fuel_each), ...)
  }
  dumps <- unlist(group$commonwealth$supply$pool$at)
  front <- switch(group$group,
    list(row("axis", "Dump 1", units("axis", 6), "anywhere on map C in Libya", "60.34", away = 5, together = 3),
         row("axis", "Dump 2", units("axis", 7), "anywhere on map C in Libya", "60.34", away = 5, together = 3),
         row("axis", "dummies", list(), "anywhere on map C in Libya", "60.34", dummy = 6, away = 5, together = 3),
         row("commonwealth", "Dump 1", units("commonwealth", 3), "anywhere on map D", "60.44", special = "west of D3714", together = 3),
         row("commonwealth", "dummies", list(), "anywhere on map D", "60.44", dummy = 3, special = "west of D3714", together = 3)),
    list(row("axis", "supply units", units("axis", 1), "between El Agheila A1816 and Nofilia A2703", "61.72", dummy = 3, special = "road"),
         row("commonwealth", "supply units", units("commonwealth", 3), paste(dumps, collapse = ", "), "61.72", dummy = 4, per_hex = 2)),
    list(row("axis", "Group 1", units("axis", 7), "Gazala B4933, Rotunda Segnali B4432", "62.62", dummy = 2, special = "or maps: B 99"),
         row("commonwealth", "Group 1", units("commonwealth", 6), "Oxford Circus C3532, Bir al Sheferzen C3419, Sidi Suleiman C3721", "62.62", dummy = 2,
             special = "or maps: D 2", per_hex = 1)),
    list(row("commonwealth", "front line", units("commonwealth", 1), "anywhere on map D or E", "63.82", special = "front"),
         row("commonwealth", "rear", units("commonwealth", 2), "anywhere on map E", "63.82", special = "behind front"),
         row("axis", retreat_dump_label("other dumps"), units("axis", 1), "anywhere on maps A to D", "63.82", dummy = 2, special = "four in the rear"),
         row("axis", retreat_dump_label("map D dumps"), units("axis", 2), "anywhere on maps A to C", "63.82", dummy = 1))
  )
  if (!air) return(front)
  given <- function(side) group[[side]]$abstract_supply$air_game_extra
  fields <- switch(group$group,
    list(row("axis", "air facilities", given("axis"), "air facility", "60.34", special = "air facility"),
         row("commonwealth", "air facilities", given("commonwealth"), "air facility", "60.44", special = "air facility")),
    list(row("axis", "air facilities", given("axis"), "air facility", "61.73", special = "air facility"),
         row("commonwealth", "air facilities", given("commonwealth"), "air facility", "61.73", special = "air facility")),
    list(),
    list(row("axis", "air facilities", list(supply_units = 9, ammo_each = 30, fuel_each = 50), "air facility", "63.83", special = "air facility"),
         row("commonwealth", "depots", list(supply_units = 2, ammo_each = 40, fuel_each = 180), "air facility", "63.83", kind = "depot", special = "air facility", per_hex = 1))
  )
  c(front, fields)
}

# 62.63, 63.83: with the air game these stand at every air facility of the kind named.
# 62.35, 62.45, 63.45: what each air facility on the maps holds at the start.
stock_facility <- function(state, group, hex, kind, side) {
  if (!state$options$air || !kind %in% air_facilities || !on_map(hex)) return(state)
  if (!state$options$logistics) {
    # 62.63: a regular supply unit at each airfield, for the Commonwealth also at its other facilities
    if (group$group != 3 || (side == "axis" && kind != "airfield")) return(state)
    field <- kind == "airfield"
    return(new_supply_unit(state, hex, side, "supply unit", if (field) 30 else 5, if (field) 40 else 15))
  }
  amounts <- group[[side]]$supply[[if (kind == "airfield") "each_airfield" else "each_strip_basin_area"]]
  if (is.null(amounts)) return(state)
  add_dump(state, hex, side, amounts$ammo, amounts$fuel, amounts$stores, amounts$water) |>
    note(c(`3 commonwealth` = "62.35", `3 axis` = "62.45", `4 axis` = "63.45")[[paste(group$group, side)]], "the ", kind, " in ", hex, " starts with supplies")
}

start_facility_supplies <- function(state, group) {
  if (state$options$air) {
    fields <- distinct(filter(state$works, .data$kind %in% air_facilities, on_map(.data$hex)), .data$hex, .data$kind, .data$side)
    for (i in seq_len(nrow(fields))) state <- stock_facility(state, group, fields$hex[i], fields$kind[i], fields$side[i])
  }
  if (state$options$logistics || !state$options$air) return(state)
  if (group$group == 4) for (hex in c("D3714", "C4807")) state <- new_supply_unit(state, hex, "axis", "depot", 40, 180)
  state
}

road_between <- function(map, from, to) {
  roads <- filter(map$routes, .data$type == "road")
  before <- set_names(NA_character_, from)
  edge <- from
  while (length(edge) > 0 && !to %in% names(before)) {
    ahead <- bind_rows(tibble(at = roads$from, to = roads$to), tibble(at = roads$to, to = roads$from)) |>
      filter(.data$at %in% edge, !.data$to %in% names(before)) |>
      distinct(.data$to, .keep_all = TRUE)
    before <- c(before, set_names(ahead$at, ahead$to))
    edge <- ahead$to
  }
  way <- intersect(to, names(before))
  while (length(way) > 0 && !is.na(before[[way[1]]])) way <- c(before[[way[1]]], way)
  way
}

truck_area <- function(label) {
  case_when(
    str_detect(label, "air facilit") ~ "air facility",
    str_detect(label, "^any purpose|^anywhere \\(|^other$") ~ "anywhere on maps A to E",
    str_detect(label, "^maps? ") ~ paste("anywhere on", label),
    str_detect(label, "Alexandria or Cairo") ~ "Alexandria and/or Cairo",
    .default = label
  )
}

setup_pool_table <- function(group, logistics = TRUE, air = TRUE) {
  number <- group$group
  rows <- list()
  add <- function(...) rows[[length(rows) + 1]] <<- pool_row(...)
  cases <- list(trucks = c(axis = c("60.33", "61.43", "62.44", "63.44")[number], commonwealth = c("60.43", "61.35", "62.34", "63.34")[number]),
                supply = c(axis = c("60.34", "61.44", "62.45", "63.45")[number], commonwealth = c("60.44", "61.36", "62.35", "63.35")[number]))
  for (side in c("axis", "commonwealth")) {
    convoys <- group[[side]]$trucks_2nd_3rd_line
    if (!air && !is.null(group[[side]]$trucks_air_abstracted)) {
      lump <- group[[side]]$trucks_air_abstracted
      convoys <- if (is.list(lump[[1]])) lump else list(`any purpose` = lump)
    }
    listed <- if (!logistics) unlist(group[[side]]$abstract_supply$unattached_motorization_points)
    if (!is.null(listed)) {
      where <- if (length(listed) == 1) "anywhere on maps A to E" else if_else(names(listed) == "elsewhere", "anywhere on maps A to E", "Alexandria and/or Cairo")
      for (i in seq_along(listed)) add(side, paste("motorization points", if (length(listed) > 1) names(listed)[i]) |> str_squish(), "trucks", "61.72", where[i], trucks = list(medium = listed[[i]]))
      convoys <- NULL
    }
    for (label in names(convoys)) {
      if (!is.list(convoys[[label]]) || is.null(convoys[[label]]$medium)) next
      # 62.34: this entry is the most of the listed trucks that may start near Tobruk, not trucks of its own.
      if (str_starts(label, "max_within")) next
      airfield <- str_detect(label, "air facilit")
      if (airfield && !air) next
      add(side, paste("trucks:", label), "trucks", if (!air && number == 2) "61.71" else cases$trucks[[side]], truck_area(label), trucks = convoys[[label]],
          special = if (airfield) "air facility" else NA)
    }
    lump <- group[[side]]$supply$airfields_total %||% group[[side]]$supply$air_facilities_total
    if (logistics && air && !is.null(lump)) add(side, "air facilities", "supplies", cases$supply[[side]], "air facility", amounts = lump, special = "air facility")
  }
  if (number == 2) add("axis", "first line trucks", "first line", "61.43", NA, trucks = group$axis$trucks_first_line_italian_pool)
  dumps <- function(side) group[[side]]$supply$dumps
  named <- function(side, label) detect(dumps(side), \(d) d$at == label)
  if (logistics && number == 1) {
    add("axis", "Dump 1", "dump", "60.34", "anywhere on map C in Libya", real = 1, amounts = named("axis", "Dump 1"), away = 5)
    add("axis", "Dump 2", "dump", "60.34", "anywhere on map C in Libya", real = 1, amounts = named("axis", "Dump 2"), away = 5)
    add("axis", "dummy dumps", "dump", "60.34", "anywhere on map C in Libya", dummy = 2, away = 5)
    add("commonwealth", "Dump I", "dump", "60.44", "anywhere on map C or D in Egypt", real = 1, amounts = named("commonwealth", "Dump I"))
    add("commonwealth", "dummy dumps", "dump", "60.44", "anywhere on map C or D in Egypt", dummy = 1)
  }
  if (logistics && number == 2) {
    pool <- group$commonwealth$supply$pool
    add("commonwealth", "dumps", "dump", "61.36", paste(unlist(pool$at), collapse = ", "), real = pool$active_dumps, dummy = pool$dummies, amounts = pool,
        max_pct = pool$max_pct_per_dump, min_each = pool$min_each_per_active_dump)
    pool <- group$axis$supply$pool
    add("axis", "dumps", "dump", "61.44", "between El Agheila A1816 and Nofilia A2703", real = pool$active_dumps, dummy = pool$dummies, amounts = pool,
        max_pct = pool$max_pct_per_dump)
  }
  if (logistics && number == 3) {
    pool <- group$commonwealth$supply$pool
    add("commonwealth", "dumps", "dump", "62.35", "Oxford Circus C3532, Bir al Sheferzen C3419, Sidi Suleiman C3721", real = pool$active_dumps,
        dummy = pool$dumps - pool$active_dumps, amounts = pool, min_pct = pool$min_pct_per_active_dump, special = "or maps: D 2, C 1")
    pool <- group$axis$supply$pool
    add("axis", "dumps", "dump", "62.45", "Gazala B4933, Rotunda Segnali B4432", real = pool$active_dumps %||% 3, dummy = (pool$dumps %||% 5) - (pool$active_dumps %||% 3),
        amounts = list(ammo = pool$ammo %||% 700, fuel = pool$fuel %||% 1350, stores = pool$stores %||% 150, water = pool$water %||% 400),
        min_pct = pool$min_pct_per_active_dump %||% 20, special = "or maps: B 3")
  }
  if (logistics && number == 4) {
    supply <- group$commonwealth$supply
    totals <- if (air) supply else supply$air_abstracted
    add("commonwealth", "front line dumps", "dump", if (air) "63.35" else "63.81", "anywhere on map D or E", real = 5, amounts = totals$front_line_total, special = "front")
    add("commonwealth", "other dumps", "dump", if (air) "63.35" else "63.81", "anywhere on map E", real = supply$dumps - 3, dummy = supply$dummies,
        amounts = totals$other_total, special = "behind front")
    axis <- group$axis$supply
    add("axis", "map D dumps", "dump", "63.45", "anywhere on map D", real = 5, dummy = axis$pool$dummies, amounts = detect(axis$dumps, \(d) d$at == "map D dumps"),
        max_pct = axis$pool$max_pct_per_dump)
    add("axis", "other dumps", "dump", "63.45", "anywhere on maps A to C", real = axis$pool$dumps - axis$pool$dummies, dummy = axis$pool$dummies,
        amounts = detect(axis$dumps, \(d) d$at == "other dumps"), max_pct = axis$pool$max_pct_per_dump)
  }
  if (!logistics) rows <- c(rows, supply_unit_pools(group, air))
  if (number == 2) {
    add("commonwealth", "fortifications", "fortification", "61.6", "within two hexes of Tobruk C4807", real = 4, level = 1)
    add("commonwealth", "landing strips", "landing strip", "61.33", "anywhere on maps A to E", real = 3, level = 1)
    add("axis", "airfield", "airfield", "61.42", "anywhere on map A", real = 1, level = 6, special = "west of A1816")
    add("axis", "landing strip", "landing strip", "61.42", "anywhere on map A", real = 1, level = 1, special = "west of A1816")
  }
  if (number == 3) {
    add("commonwealth", "flying boat basin", "flying boat basin", "62.33", "anywhere on map D or E", real = 1, level = 3)
    # 62.33: "any two hexes" of the oasis complex: the village and the two oases that sheet C labels with its name
    add("commonwealth", "Giarabub landing strips", "landing strip", "62.33", "Giarabub C1014, C0718, C0919", real = 2, level = 1)
    add("commonwealth", "repair facility", "temporary repair facility", "62.5", "anywhere on maps A to E", real = 1, level = 1, special = "village")
    add("axis", "landing strips", "landing strip", "62.43", "anywhere on maps A to C", real = 3, level = 1)
    add("axis", "flying boat basin", "flying boat basin", "62.43", "anywhere on map A or B", real = 1, level = 3)
    add("axis", "repair facility", "temporary repair facility", "62.5", "anywhere on maps A to E", real = 1, level = 1, special = "village")
  }
  if (number == 4) {
    add("commonwealth", "airfield", "airfield", "63.33", "anywhere on map E", real = 2, level = 6, away = 6)
    add("commonwealth", "landing strips", "landing strip", "63.33", "anywhere on map E", real = 3, level = 1, away = 6)
    add("commonwealth", "flying boat basin", "flying boat basin", "63.33", "anywhere on map E", real = 1, level = 3, away = 6)
    add("commonwealth", "alighting area", "alighting area", "63.33", "anywhere on map E", real = 1, level = 1, away = 6)
    add("axis", "airfields", "airfield", "63.43", "anywhere on maps A to D", real = 9, level = 6)
    add("axis", "landing strips", "landing strip", "63.43", "anywhere on maps A to D", real = 8, level = 1)
    add("axis", "flying boat basin", "flying boat basin", "63.43", "anywhere on maps A to D", real = 1, level = 3)
    add("axis", "alighting area", "alighting area", "63.43", "anywhere on maps A to D", real = 1, level = 1)
    add("axis", "fortifications", "fortification", "63.75", "within one hex of Bardia C4321", real = 3, level = 1)
    mines <- group$minefields
    listed <- function(side) paste(stringr::str_subset(unlist(mines[[side]]$hexes), "^[A-E]\\d{4}$"), collapse = ", ")
    add("commonwealth", "minefields", "minefield", "63.76", listed("commonwealth"), real = mines$commonwealth$real, dummy = mines$commonwealth$dummy, special = "or maps: E 5")
    add("axis", "minefields", "minefield", "63.77", listed("axis"), real = mines$axis$real, dummy = mines$axis$dummy)
    add("axis", "minefields near Tobruk", "minefield", "63.77", "within three hexes of Tobruk C4807", real = 5, dummy = 2)
    add("axis", "minefields in the rear", "minefield", "63.77", "anywhere on maps A to C", real = 2, dummy = 2, special = "not near Tobruk")
  }
  list_rbind(rows)
}

#' Free placement at the start of a scenario
#'
#' Before the first step is played the owner places what the set-up leaves open.
#' `setup_pools()` lists it. `place_setup()` puts an entry of `state$setup`, or
#' some of its units, in a hex of its area; units given several hexes may be
#' divided among them within the stacking limits (59.2), divisions that must keep
#' apart do (61.41), and a unit that starts attached to a formation goes to its
#' hex (62.41), which is that of an Italian infantry division, not an armored one. With `parent` the units start attached to a unit of their side
#' that already stands in the hex, before the stacking limit is checked (59.2).
#' A unit placed this way starts with the strength the scenario prints for it
#' (61.32, 62.31, 62.32, 62.42, 63.31, 63.32, 63.41, 63.42).
#' `setup_attach()` attaches or detaches units of one hex without cost (59.2). `setup_trucks()` moves first line trucks between units of one hex,
#' or hands out a pool of them (59.42, 61.43), `setup_load()` puts supplies on those that carry no men (53.11, 59.45); the set-up keeps first line trucks
#' apart from the second and third line trucks for supplies and for the air
#' facilities (59.41). `place_setup_trucks()` places a
#' convoy of second and third line trucks: on an air facility if they are listed
#' for the air facilities (59.43), otherwise with a friendly combat unit, at a dump,
#' in a major city, village or oasis, or for the Axis in a box (59.44); it may
#' start loaded with any supplies its trucks can carry, on top of the listed
#' supplies (59.45, 61.36, 63.35). `place_setup_dump()` places a dump, a dummy or
#' supplies of a pool: only in the area, never more than the share one dump may
#' hold nor less than a real dump must hold (61.36, 61.44, 62.35, 62.45, 63.35,
#' 63.45, 63.81), dummies never with an air facility (59.53), air facility supplies
#' only at an air facility on the map (59.52, 60.34, 60.44, 62.35, 62.45, 63.45),
#' at El Alamein ten Axis dumps in all, three of them dummies and at most five on
#' map D, none with more than a third of its pool (63.45, ruling F215),
#' and Axis dumps of 60.34 not within four hexes of the Commonwealth.
#' An air facility placed at set-up gets its supply unit also without the logistics rules
#' (62.63). In The Last Chance the Commonwealth supply units of the front line go one to each
#' named hex, and those in the rear stand more than two hexes from the front (63.82).
#' Without the logistics rules `place_setup_supply_unit()` places supply units,
#' depots and dummies instead of dumps, those that stand together in one order
#' (32.18, 60.34, 60.44, 61.72, 61.73, 62.62, 63.82, 63.83). The two Axis groups of 63.82 go
#' where the print puts them; under reading B of open point F75 their two names are swapped.
#' `place_setup_work()` places fortifications, air facilities, repair facilities
#' and minefields the scenario grants (61.33, 61.42, 61.6, 62.33, 62.43, 62.5,
#' 63.33, 63.43, 63.75, 63.76, 63.77); a minefield hex that the scenario does not
#' list by number must be one where a minefield could be built. `setup_open_items()` lists what must still be done,
#' and `require_setup_complete()` stops play until all dumps are placed (61.36).
#' All of them stop with a rule violation once play has begun (59.2).
#'
#' @inheritSection game_actions Units out of play
#' @param state A game started with [scenario_game()].
#' @param entry Row number of `state$setup`.
#' @param hex Hex name or box.
#' @param units Unit numbers of the entry to place; all that are left if `NULL`.
#' @param unit,parent,from,to Unit numbers or names; `from` may be `"pool"` for the
#'   pool of first line trucks.
#' @param detach Whether to detach.
#' @param points Light, medium and heavy truck points.
#' @param side Side.
#' @param pool Name of a pool in `setup_pools()`.
#' @param ammunition,fuel,stores,water Supply points.
#' @param dummy Whether a dummy is placed.
#' @param load Supplies the convoy starts with: `ammunition`, `fuel`, `stores`, `water`.
#'
#' @returns A game; `setup_pools()` and `setup_open_items()` tibbles.
#' @family scenarios
#' @export
#' @examples
#' game <- scenario_game("Graziani's Offensive", logistics = TRUE)
#' setup_pools(game)[, c("side", "pool", "kind", "area", "real", "dummy")]
#' game <- place_setup_dump(game, "axis", "Dump 1", "C4510")
#' stock(game, "C4510", "axis")
#' setup_open_items(game)
#' # An entry that the set-up leaves open is placed and its units are organized
#' entry <- which(game$setup$unit == "4 NZ Bde")
#' game$setup[entry, c("side", "unit", "at", "placed")]
#' game <- place_setup(game, entry, "E3613") |>
#'   setup_attach("18th NZ Bn", "4th New Zealand Bde HQ") |>
#'   setup_trucks("1st CCNN Div HQ", "129th Infantry Bn", c(0, 5, 0)) |>
#'   setup_load("129th Infantry Bn", c(fuel = 20)) |>
#'   place_setup_trucks("axis", "trucks: Tripoli", "Tripoli", c(0, 10, 0), load = c(fuel = 100))
#' game_log(game, 4)[, c("case", "text")]
#' # Without the logistics rules
#' scenario_game("Graziani's Offensive") |>
#'   place_setup_supply_unit("axis", "Dump 1", "C4510") |>
#'   supply_units("axis", "C4510")
#' # Play cannot begin while a dump is still to be placed
#' tryCatch(require_setup_complete(game), rule_violation = function(cnd) conditionMessage(cnd))
#' # Works that a scenario grants; scenario_game() takes more than five seconds
#' race <- scenario_game("The Race for Tobruk")
#' race <- place_setup_work(race, "commonwealth", "fortifications", "C4806")
#' race$works[race$works$hex == "C4806", ]
setup_pools <- function(state) {
  local_rulings(state)
  state$setup_pools
}

setup_is_open <- function(state) get_mark(state, "game", "setup open") == 1

pool_of <- function(state, side, pool) {
  row <- which(state$setup_pools$side == side & state$setup_pools$pool == pool)
  if (length(row) != 1) abort(paste0("There is no pool ", pool, " for ", side, ". See setup_pools()."))
  row
}

air_facility_at <- function(state, hex, side) {
  any(state$works$hex == hex & state$works$side %in% side & state$works$kind %in% c("airfield", "landing strip", "flying boat basin", "alighting area"))
}

front_line <- function(state) {
  axis <- unique(state$units$hex[which(state$units$active & state$units$side == "axis" & on_map(state$units$hex))])
  keep_recent("front", axis, \() {
    near <- unique(unlist(map(axis, \(h) {
      around <- hex_neighbours(h)
      around[hex_column(around) > hex_column(h)]
    })))
    union(setdiff(near, axis), hex_id(c("E3002", "E2805", "E2403")))
  })
}

post_ok <- function(state, pool, hex) {
  bare <- front_posts(state, pool$kind)
  hex %in% bare || pool$real > length(bare)
}

pool_hex_ok <- function(state, pool, hex) {
  areas <- str_split_1(pool$area, "(?<=\\d), (?=[A-Z])")
  inside <- if (all(str_detect(areas, "[A-E]\\d{4}$")) && length(areas) > 1) hex %in% unlist(map(areas, hexes_of)) else setup_hex_ok(pool$area, hex, state$map)
  special <- pool$special
  if (special %in% "air facility") inside <- on_map(hex) && air_facility_at(state, hex, pool$side)
  extra <- str_match(special, "^or maps: (.*)$")[, 2]
  if (!is.na(extra) && !inside) {
    allowed <- stringr::str_match_all(extra, "([A-E]) (\\d+)")[[1]]
    section <- str_sub(hex, 1, 1)
    limit <- as.numeric(allowed[match(section, allowed[, 2]), 3])
    key <- paste(pool$side, pool$pool, section)
    inside <- on_map(hex) && !is.na(limit) && (get_mark(state, key, "free sites") < limit || get_mark(state, key, paste("free site", hex)) > 0)
  }
  foes <- unique(state$units$hex[which(state$units$active & state$units$side != pool$side & on_map(state$units$hex))])
  far <- is.na(pool$away) || !on_map(hex) || length(foes) == 0 || min(hex_distance(hex, foes)) >= pool$away
  where <- case_when(
    special %in% "front" ~ hex %in% front_line(state) && post_ok(state, pool, hex),
    special %in% "behind front" ~ on_map(hex) && min(hex_distance(hex, front_line(state))) > if (pool$kind == "supply unit") 2 else 1,
    str_detect(coalesce(special, ""), "^west of ") ~ on_map(hex) && hex_xy(hex)$x < hex_xy(coalesce(str_extract(special, "[A-E]\\d{4}$"), "A1816"))$x,
    special %in% "road" ~ hex %in% road_between(state$map, "A1816", "A2703"),
    special %in% "not near Tobruk" ~ on_map(hex) && hex_distance(hex, "C4807") > 5,
    special %in% "village" ~ !hex %in% state$map$hexes$hex || state$map$hexes$place[match(hex, state$map$hexes$hex)] %in% c("village", "major city"),
    .default = TRUE
  )
  isTRUE(inside) && far && isTRUE(where)
}

# 63.45: ten dumps in all, seven real and three dummies, at most five of them on map D. Two pools share these limits.
ten_dumps <- function(state, hex, dummy) {
  key <- "axis ten dumps"
  for (what in c(if (dummy) "dummy" else "real", if (str_sub(hex, 1, 1) == "D") "map D")) {
    state <- set_mark(state, key, what, get_mark(state, key, what) + 1, "game")
  }
  pools <- state$setup_pools
  mine <- pools$case %in% "63.45" & pools$kind == "dump"
  desert <- if_else(pools$pool == "map D dumps", 5 - get_mark(state, key, "map D"), Inf)
  pools$real[mine] <- pmin(pools$real, 7 - get_mark(state, key, "real"), desert)[mine]
  pools$dummy[mine] <- pmin(pools$dummy, 3 - get_mark(state, key, "dummy"), desert)[mine]
  state$setup_pools <- pools
  state
}

# 63.35: ten dumps in all, at most five of them on the front line and one each at the three named hexes.
allied_dumps <- function(pools, bare, real = 0, front = 0) {
  mine <- pools$case %in% c("63.35", "63.81") & pools$kind == "dump"
  room <- if_else(pools$special %in% "front", min(5 - front, 10 - real), 10 - real - length(bare))
  pools$real[mine] <- pmin(pools$real, room)[mine]
  pools
}

front_posts <- function(state, kind = "dump") {
  posts <- hex_id(c("E3002", "E2805", "E2403"))
  setdiff(posts, state$supplies$hex[state$supplies$side == "commonwealth" & state$supplies$kind == kind])
}

count_free_site <- function(state, pool, hex) {
  if (!str_detect(coalesce(pool$special, ""), "^or maps") || setup_hex_ok(pool$area, hex) || hex %in% unlist(map(str_split_1(pool$area, ", "), hexes_of))) return(state)
  key <- paste(pool$side, pool$pool, str_sub(hex, 1, 1))
  if (get_mark(state, key, paste("free site", hex)) > 0) return(state)
  set_mark(state, key, paste("free site", hex), 1, "game") |>
    set_mark(key, "free sites", get_mark(state, key, "free sites") + 1, "game")
}

#' @rdname setup_pools
#' @export
place_setup <- function(state, entry = 1, hex = "C2002", units = NULL, parent = NULL) {
  local_rulings(state)
  require_rule(setup_is_open(state), "59.2", "The set-up is over once play has begun.")
  line <- state$setup[entry, ]
  left <- setdiff(line$units[[1]], state$units$unit_id)
  ids <- units %||% left
  require_rule(length(ids) > 0 && all(ids %in% left), "59.2", "These units are not waiting to be placed in this entry.")
  hex <- hex_id(hex)
  require_rule(!is_sea(hex), "8.32", paste(hex, "is a sea hex."))
  require_rule(!any(state$units$active & state$units$hex == hex & state$units$side != line$side), "8.13", paste("The enemy stands in", hex))
  area <- setup_area(line$at)
  if (area$kind == "with") {
    hosts <- filter(infantry_division_hosts(state, line$side), .data$hex == .env$hex)
    require_rule(nrow(hosts) > 0, "62.41", "The unit starts attached to an Italian infantry division and goes to its hex.")
  } else if (area$kind == "beside") {
    require_rule(any(state$units$active & state$units$nation == area$nation & state$units$hex == hex), "31.0", paste("No", area$nation, "unit stands in", hex))
  } else {
    require_rule(setup_hex_ok(area, hex, state$map), "59.2", paste0(hex, " is outside the area of this entry: ", line$at, "."))
  }
  if (area$kind == "between" && area$apart > 0) {
    others <- filter(state$units, .data$side == line$side, .data$stacking >= 5, on_map(.data$hex), .data$hex != .env$hex,
                     .data$unit_id %in% unlist(state$setup$units[state$setup$at == line$at]))
    close <- nrow(others) > 0 && min(map_dbl(others$hex, \(h) hex_distance(hex, h))) <= area$apart
    require_rule(!close, "61.41", paste("The divisions set up more than", area$apart, "hexes apart."))
  }
  state <- put_entry(state, line, hex, ids)
  if (area$kind == "with") state <- set_units(state, ids, attached_to = hosts$unit_id[1])
  if (!is.null(parent)) {
    head <- unit_of(state, parent)
    require_rule(head$hex == hex && head$side == line$side, "59.2", "Only units set up in one hex may be organized together.")
    loose <- filter(state$units, .data$unit_id %in% ids, is.na(.data$attached_to), .data$unit_id != head$unit_id)$unit_id
    state <- set_units(state, loose, attached_to = head$unit_id)
  }
  require_rule(!on_map(hex) || !hex %in% state$map$hexes$hex || stack_ok(state, hex), "59.2", paste("Units are divided among their hexes within the stacking limit;", hex, "would be over it."))
  if (all(line$units[[1]] %in% state$units$unit_id)) state$setup$placed[entry] <- TRUE
  note(state, "59.2", line$unit, " sets up in ", hex)
}

#' @rdname setup_pools
#' @export
setup_load <- function(state, unit, load = c(ammunition = 0, fuel = 0, stores = 0, water = 0)) {
  local_rulings(state)
  require_rule(setup_is_open(state), "59.45", "First line trucks are loaded without cost before play begins.")
  me <- unit_in_play(state, unit)
  load <- utils::modifyList(list(ammunition = 0, fuel = 0, stores = 0, water = 0), as.list(load))
  held <- filter(state$supplies, .data$kind == "cargo", .data$holder %in% as.character(me$unit_id))
  trucks <- c(me$light, me$medium, me$heavy)
  share <- cargo_share(trucks, sum(held$ammunition) + load$ammunition, sum(held$fuel) + load$fuel, sum(held$stores) + load$stores, sum(held$water) + load$water)
  require_rule(share <= 1 + 1e-9, "59.45", paste0("The load is ", round(100 * share), "% of what the trucks of ", me$name, " carry."))
  put_supplies(state, me$hex, me$side, "cargo", as.character(me$unit_id), load$ammunition, load$fuel, load$stores, load$water) |>
    note("59.45", me$name, " starts with ", paste(unlist(load), names(load), collapse = ", "), " on its trucks")
}

#' @rdname setup_pools
#' @export
setup_attach <- function(state, unit, parent, detach = FALSE) {
  local_rulings(state)
  require_rule(setup_is_open(state), "59.2", "Free attachment ends when play begins.")
  me <- unit_in_play(state, unit)
  if (detach) {
    return(note(set_units(state, me$unit_id, attached_to = NA_integer_), "59.2", me$name, " starts detached"))
  }
  over <- unit_in_play(state, parent)
  if (is_autoblinda(me)) {
    require_rule(over$side == "axis" && !over$category %in% c("truck", "sgsu", "replacement"), "60.31", "An Autoblinda 40 point goes to an Axis combat unit.")
    require_rule(!any(is_autoblinda(state$units[state$units$attached_to %in% over$unit_id, ])), "60.31", "The two Autoblinda 40 points go to different units.")
    state <- set_units(state, me$unit_id, hex = over$hex, category = "recce", basic_morale = over$basic_morale, morale = over$morale)
    me <- unit_of(state, me$unit_id)
  }
  require_rule(me$hex == over$hex && me$side == over$side, "59.2", "Only units set up in one hex may be organized together.")
  state |>
    set_units(me$unit_id, attached_to = over$unit_id) |>
    note("59.2", me$name, " starts attached to ", over$name)
}

#' @rdname setup_pools
#' @export
setup_trucks <- function(state, from = "pool", to, points = c(0, 1, 0)) {
  local_rulings(state)
  require_rule(setup_is_open(state), "59.42", "First line trucks are divided before play begins.")
  types <- c("light", "medium", "heavy")
  taker <- unit_of(state, to)
  require_rule(!taker$category %in% c("truck", "sgsu"), "59.42", "First line trucks go to units, not to convoys.")
  if (identical(from, "pool")) {
    row <- which(state$setup_pools$side == taker$side & state$setup_pools$kind == "first line")
    require_rule(length(row) == 1, "59.42", "This side has no pool of first line trucks.")
    require_rule(taker$nation == "Italian", "61.43", "The pooled first line trucks are Italian.")
    left <- unlist(state$setup_pools[row, types]) - points
    require_rule(all(left >= 0) && all(points >= 0), "61.43", "The pool does not hold that many truck points.")
    state$setup_pools[row, types] <- as.list(left)
  } else {
    giver <- unit_of(state, from)
    require_rule(giver$hex == taker$hex && giver$side == taker$side, "59.42", "First line trucks stay with the units of the hex they are listed in.")
    left <- unlist(giver[types]) - points
    require_rule(all(left >= 0) && all(points >= 0), "59.42", paste(giver$name, "does not have that many truck points."))
    state <- set_units(state, giver$unit_id, light = left[[1]], medium = left[[2]], heavy = left[[3]])
  }
  have <- unlist(taker[types]) + points
  state <- set_units(state, taker$unit_id, light = have[[1]], medium = have[[2]], heavy = have[[3]])
  if (!identical(from, "pool")) state <- hand_over_cargo(state, giver$unit_id, taker$unit_id, unlist(giver[types]))
  state |>
    note(if (identical(from, "pool")) "61.43" else "59.42", taker$name, " starts with ", paste(have, types, collapse = ", "), " truck points")
}

#' @rdname setup_pools
#' @export
place_setup_trucks <- function(state, side = "axis", pool = "trucks: Tripoli", hex = "Tripoli", points = c(0, 1, 0),
                               load = c(ammunition = 0, fuel = 0, stores = 0, water = 0)) {
  local_rulings(state)
  row <- pool_of(state, side, pool)
  spec <- state$setup_pools[row, ]
  require_rule(setup_is_open(state), spec$case, "Convoys are placed before play begins.")
  require_rule(spec$kind == "trucks", spec$case, "This pool holds no second or third line trucks.")
  hex <- hex_id(hex)
  types <- c("light", "medium", "heavy")
  left <- unlist(spec[types]) - points
  require_rule(all(points >= 0) && sum(points) > 0 && all(left >= 0), spec$case, "The pool does not hold that many truck points.")
  if (spec$special %in% "air facility") {
    require_rule(on_map(hex) && air_facility_at(state, hex, side), "59.43", "Trucks listed for the air facilities start on an air facility.")
  } else {
    off_map <- side == "axis" && hex %in% boxes && str_detect(spec$area, "^anywhere on maps A to E")
    require_rule(off_map || pool_hex_ok(state, spec, hex), spec$case, paste0(hex, " is outside the area of these trucks: ", spec$area, "."))
    company <- nrow(combat_units(state, side, hex)) > 0
    dump <- any(state$supplies$hex == hex & state$supplies$side == side & (is.na(state$supplies$holder) | state$supplies$kind == "supply unit"))
    town <- state$map$hexes$place[match(hex, state$map$hexes$hex)] %in% c("major city", "village", "oasis") || hex %in% unlist(gazetteer()$hexes)
    box <- side == "axis" && hex %in% boxes
    require_rule(company || dump || town || box, "59.44", "Supply trucks start with a friendly combat unit, at a dump, in a city, village or oasis, or for the Axis off the map.")
  }
  if (spec$case == "62.34" && on_map(hex) && hex_distance(hex, "C4807") <= 5) {
    near <- filter(state$units, .data$side == .env$side, .data$category == "truck", on_map(.data$hex))
    near <- near[map_dbl(near$hex, \(h) hex_distance(h, "C4807")) <= 5, ]
    total <- c(sum(near$light), sum(near$medium), sum(near$heavy)) + points
    require_rule(all(total <= c(10, 20, 10)), "62.34", "At most 10 light, 20 medium and 10 heavy truck points start within five hexes of Tobruk.")
  }
  load <- utils::modifyList(list(ammunition = 0, fuel = 0, stores = 0, water = 0), as.list(load))
  require_rule(state$options$logistics || sum(unlist(load)) == 0, "32.0", "Without the logistics rules only supply units hold supplies.")
  share <- cargo_share(points, load$ammunition, load$fuel, load$stores, load$water)
  require_rule(share <= 1 + 1e-9, "59.45", paste0("The load is ", round(100 * share), "% of what these trucks carry."))
  state$setup_pools[row, types] <- as.list(left)
  state <- add_custom_unit(state, paste(side, "convoy", nrow(state$units) + 1), if (side == "axis") "Italian" else "Commonwealth", hex, trucks = points)
  id <- max(state$units$unit_id)
  if (sum(unlist(load)) > 0) state <- put_supplies(state, hex, side, "cargo", as.character(id), load$ammunition, load$fuel, load$stores, load$water)
  note(state, if (sum(unlist(load)) > 0) "59.45" else spec$case, "a convoy of ", paste(points, types, collapse = ", "), " truck points starts in ", hex)
}

#' @rdname setup_pools
#' @export
place_setup_supply_unit <- function(state, side = "axis", pool = "Dump 1", hex = "C4510", dummy = FALSE) {
  local_rulings(state)
  row <- pool_of(state, side, pool)
  spec <- state$setup_pools[row, ]
  require_rule(setup_is_open(state), spec$case, "Supply units are placed before play begins.")
  require_rule(spec$kind %in% c("supply unit", "depot"), spec$case, "This pool holds no supply units.")
  hex <- hex_id(hex)
  require_rule(pool_hex_ok(state, spec, hex), spec$case, paste0(hex, " is not a place for this pool: ", spec$area, "."))
  what <- if (dummy) "dummy" else "real"
  require_rule(spec[[what]] >= spec$together, spec$case, paste("No", if (dummy) "dummy" else spec$kind, "is left in this pool."))
  kind <- if (dummy) "dummy supply unit" else spec$kind
  here <- paste(side, pool, hex)
  if (!dummy) require_rule(get_mark(state, here, "supply units placed") < spec$per_hex, spec$case, paste("At most", spec$per_hex, "units of this pool stand in a hex."))
  if (spec$special %in% "four in the rear" && on_map(hex) && str_sub(hex, 1, 1) != "D") {
    require_rule(get_mark(state, paste(side, pool), "supply units in the rear") < 4, spec$case, "At most four units and dummies of this pool stand on maps A to C.")
    state <- set_mark(state, paste(side, pool), "supply units in the rear", get_mark(state, paste(side, pool), "supply units in the rear") + 1, "game")
  }
  state <- count_free_site(state, spec, hex)
  for (i in seq_len(spec$together)) {
    require_rule(supply_stack_ok(state, hex, kind), "32.14", paste("Too many supply units in", hex))
    state <- new_supply_unit(state, hex, side, kind, if (dummy) 0 else spec$ammunition, if (dummy) 0 else spec$fuel)
  }
  if (!dummy) state <- set_mark(state, here, "supply units placed", get_mark(state, here, "supply units placed") + 1, "game")
  if (dummy) state <- set_mark(state, side, "dummies placed", get_mark(state, side, "dummies placed") + spec$together, "game")
  state$setup_pools[[what]][row] <- spec[[what]] - spec$together
  note(state, spec$case, side, " places ", spec$together, " ", kind, " in ", hex)
}

#' @rdname setup_pools
#' @export
place_setup_dump <- function(state, side = "axis", pool = "Dump 1", hex = "C4510", ammunition = NULL, fuel = NULL, stores = NULL, water = NULL,
                             dummy = FALSE) {
  local_rulings(state)
  row <- pool_of(state, side, pool)
  spec <- state$setup_pools[row, ]
  kinds <- c("ammunition", "fuel", "stores", "water")
  require_rule(setup_is_open(state), spec$case, "Dumps are placed before play begins.")
  require_rule(spec$kind %in% c("dump", "supplies"), spec$case, "This pool holds no supplies.")
  hex <- hex_id(hex)
  here <- paste(side, pool, hex)
  more <- !dummy && get_mark(state, here, "dump placed") > 0
  require_rule(more || pool_hex_ok(state, spec, hex), if (spec$special %in% "air facility") "59.52" else spec$case,
               paste0(hex, " is not a place for this pool: ", spec$area, "."))
  if (dummy) {
    require_rule(spec$dummy >= 1, spec$case, "No dummy dump is left in this pool.")
    require_rule(!air_facility_at(state, hex, c("axis", "commonwealth")), "59.53", "A dummy dump may not share a hex with an air facility.")
    state <- count_free_site(state, spec, hex)
    state$setup_pools$dummy[row] <- spec$dummy - 1
    if (spec$case == "63.45") state <- ten_dumps(state, hex, TRUE)
    return(note(add_dump(state, hex, side, kind = "dummy"), "59.53", "a dummy dump starts in ", hex))
  }
  total <- get_mark(state, paste(side, pool, kinds), "pool total", unlist(spec[kinds]))
  whole <- !more && spec$kind == "dump" && spec$real == 1 && is.na(spec$max_pct) && is.na(spec$min_pct)
  given <- list(ammunition, fuel, stores, water)
  amounts <- map2_dbl(given, unlist(spec[kinds]), \(x, rest) x %||% if (whole) rest else 0)
  names(amounts) <- kinds
  require_rule(all(amounts >= 0) && all(amounts <= unlist(spec[kinds]) + 1e-9), spec$case, "The pool does not hold that much.")
  if (spec$kind == "dump") {
    require_rule(more || spec$real >= 1, spec$case, "No dump is left in this pool.")
    if (whole) require_rule(all(amounts == unlist(spec[kinds])), spec$case, "This dump is placed with all its supplies.")
    if (!is.na(spec$max_pct)) {
      held <- unlist(stock(state, hex, side)[kinds])
      most <- if (spec$case == "63.45" && ruling("F215") == "A") ceiling(total / 3) else total * spec$max_pct / 100
      require_rule(all(held + amounts <= most + 1e-9), spec$case, paste0("No dump may hold more than ", spec$max_pct, "% of any kind of supply."))
    }
    if (!more && !is.na(spec$min_pct)) require_rule(all(amounts >= total * spec$min_pct / 100 - 1e-9), spec$case, paste0("An active dump gets at least ", spec$min_pct, "% of each kind."))
    if (!more && !is.na(spec$min_each)) require_rule(all(amounts[total > 0] >= spec$min_each), spec$case, paste("A real dump holds at least", spec$min_each, "points of each kind."))
    if (!more) {
      if (spec$special %in% "front") {
        require_rule(get_mark(state, "commonwealth", "front dumps") < 5, "63.35", "At most five dumps stand on the front line.")
        state <- add_count(state, "commonwealth", "front dumps", 1, "game")
      }
      state <- count_free_site(state, spec, hex)
      state$setup_pools$real[row] <- spec$real - 1
      if (spec$case == "63.45") state <- ten_dumps(state, hex, FALSE)
      if (spec$case %in% c("63.35", "63.81")) {
        state <- add_count(state, "commonwealth", "ten dumps", 1, "game")
        state$setup_pools <- allied_dumps(state$setup_pools, setdiff(front_posts(state), hex), get_mark(state, "commonwealth", "ten dumps"), get_mark(state, "commonwealth", "front dumps"))
      }
      state <- set_mark(state, here, "dump placed", 1, "game")
    }
  }
  for (i in seq_along(kinds)) state <- set_mark(state, paste(side, pool, kinds[i]), "pool total", total[[i]], "game")
  state$setup_pools[row, kinds] <- as.list(unlist(spec[kinds]) - amounts)
  state |>
    add_dump(hex, side, amounts[["ammunition"]], amounts[["fuel"]], amounts[["stores"]], amounts[["water"]]) |>
    note(spec$case, side, " supplies start in ", hex, ": ", paste(amounts, kinds, collapse = ", "))
}

#' @rdname setup_pools
#' @export
place_setup_work <- function(state, side = "commonwealth", pool = "fortifications", hex = "C4806", dummy = FALSE) {
  local_rulings(state)
  row <- pool_of(state, side, pool)
  spec <- state$setup_pools[row, ]
  require_rule(setup_is_open(state), spec$case, "Works are placed before play begins.")
  require_rule(!spec$kind %in% c("dump", "supplies", "trucks", "first line"), spec$case, "This pool holds no works.")
  hex <- hex_id(hex)
  require_rule(pool_hex_ok(state, spec, hex), spec$case, paste0(hex, " is not a place for this pool: ", spec$area, "."))
  require_rule(if (dummy) spec$dummy >= 1 else spec$real >= 1, spec$case, "Nothing of that kind is left in this pool.")
  kind <- if (dummy) paste("dummy", spec$kind) else spec$kind
  require_rule(!any(state$works$hex == hex & state$works$kind %in% c(spec$kind, paste("dummy", spec$kind))), spec$case, paste("There is one in", hex, "already."))
  if (spec$kind == "minefield" && hex %in% state$map$hexes$hex && !hex %in% setup_area(spec$area)$hexes) {
    place <- state$map$hexes[match(hex, state$map$hexes$hex), ]
    require_rule(construction_site_ok(kind, place$terrain, place$place, place$coastal), "63.77", paste("No minefield can be built in", hex))
  }
  if (spec$kind == "airfield" && spec$case == "63.33") {
    require_rule(!hex %in% state$map$hexes$hex || !state$map$hexes$name[match(hex, state$map$hexes$hex)] %in% "Qattara Depression", "63.33",
                 "No air facility is placed in the Qattara Depression.")
  }
  state <- count_free_site(state, spec, hex)
  state$setup_pools[[if (dummy) "dummy" else "real"]][row] <- spec[[if (dummy) "dummy" else "real"]] - 1
  top <- c(airfield = 6, `landing strip` = 1, `flying boat basin` = 3, `alighting area` = 1)
  level <- coalesce(spec$level, if (dummy) 0 else 1)
  state |>
    add_work(hex, kind, level, side, if (spec$kind %in% names(top)) top[[spec$kind]] else max(level, 1)) |>
    note(spec$case, "a ", kind, " of ", side, " starts in ", hex) |>
    stock_facility(scenario_group(state$options$scenario), hex, kind, side)
}

#' @rdname setup_pools
#' @export
setup_open_items <- function(state) {
  local_rulings(state)
  waiting <- state$setup[!state$setup$placed & lengths(state$setup$units) > 0, ]
  pools <- state$setup_pools
  kinds <- c("ammunition", "fuel", "stores", "water")
  must <- filter(pools, .data$kind == "dump", .data$case %in% c("61.36", "60.34", "60.44"), .data$real + .data$dummy > 0)
  bind_rows(
    tibble(case = "59.2", side = waiting$side, item = waiting$unit, where = waiting$at, required = TRUE),
    tibble(case = must$case, side = must$side, item = paste0(must$pool, ": ", must$real, " dumps and ", must$dummy, " dummies"), where = must$area, required = TRUE),
    pools |>
      filter(!(.data$pool %in% must$pool & .data$side %in% must$side), .data$real + .data$dummy + rowSums(dplyr::pick(all_of(kinds))) + .data$light + .data$medium + .data$heavy > 0) |>
      transmute(case = .data$case, side = .data$side, item = .data$pool, where = .data$area, required = FALSE)
  )
}

#' @rdname setup_pools
#' @export
require_setup_complete <- function(state) {
  local_rulings(state)
  open <- filter(setup_open_items(state), .data$required, .data$case != "59.2")
  require_rule(nrow(open) == 0, c(open$case, "59.2")[1], paste("Still to place:", paste(open$item, collapse = "; ")))
  invisible(state)
}
#' Motorization points and starting loads
#'
#' When the logistics game is not played, trucks become motorization points and
#' supplies become supply units (59.61, 59.62). `motorization_points()` counts the
#' points of a set-up: by 59.63 a medium or heavy truck point is one, light trucks
#' none, so 10 light, 25 medium and 10 heavy give 35. The scenarios bring points
#' in during play at the rate of medium trucks alone when the air game is not
#' played either (60.92, 61.72, 62.62, 63.82) and of medium and heavy trucks when
#' it is (60.93, 61.73, 62.63, 63.83); `motorization_rate()` gives that.
#' `starting_supply_units()` gives what unattached points in a hex may carry at
#' the start: a regular supply unit for each full 30, and at an air facility a
#' depot for each full 50 first (59.66); points left over carry nothing, and the
#' Tripoli and Tunisia boxes count as hexes. `attached_point_load()` is the load
#' of attached points that carry no men or guns, 1 ammunition or 3 fuel a point.
#' `load_starting_points()` makes such loads before play begins: a convoy gives 30 of
#' its points a full supply unit, or 50 at an air facility a depot, and the attached
#' points of another unit take ammunition or fuel, which the unit uses before it
#' draws on a supply unit (59.66).
#' `loaded_points_may_detach()` tells whether such points may leave their unit
#' while loaded: only to stay with another combat unit of the same parent.
#' `setup_motorization()` counts the points of a game hex by hex, with the trucks
#' of air facilities left out when the air game is not played (59.63, 59.64).
#'
#' @inheritSection game_actions Units out of play
#' @param light,medium,heavy Truck points.
#' @param air Whether the air game is played.
#' @param points Motorization points.
#' @param air_facility Whether the points stand at an air facility.
#' @param load `"ammunition"` or `"fuel"`.
#' @param loaded Whether the points still carry their starting supplies.
#' @param same_parent Whether they go to a combat unit of the same parent.
#' @param unit Unit number or name.
#' @param ammunition,fuel Points loaded on the attached motorization points.
#' @param depot Whether the convoy starts with a depot.
#' @param state A game.
#'
#' @returns Numbers, a tibble or a logical; `load_starting_points()` a game.
#' @family scenarios
#' @export
#' @examples
#' motorization_points(10, 25, 10)
#' motorization_rate(medium = 40, heavy = 10, air = FALSE)
#' starting_supply_units(80, air_facility = TRUE)
#' starting_supply_units(100)
#' attached_point_load(4, "fuel")
#' loaded_points_may_detach(loaded = TRUE, same_parent = FALSE)
#' loaded_points_may_detach(loaded = TRUE, same_parent = TRUE)
#' game <- game_new(example_map(), strict = FALSE) |>
#'   add_custom_unit("Foot", "Italian", "C2002", strength_of("s", 6, "Italian"),
#'     trucks = c(10, 25, 10)) |>
#'   add_custom_unit("Convoy", "Italian", "C2002", trucks = c(5, 30, 0))
#' setup_motorization(game)
#' # scenario_game() on the printed map takes more than five seconds
#' # Before a scenario begins: a convoy with a supply unit, a battery with ammunition
#' crusader <- scenario_game("Operation Crusader", printed_map())
#' crusader <- crusader |>
#'   add_custom_unit("Column", "German", "C4210", trucks = c(0, 40, 0)) |>
#'   add_custom_unit("Battery", "German", "C4210",
#'     strength_of("10.5cm (leFH18) Light Field Howitzer", 2), category = "artillery",
#'     trucks = c(0, 10, 0)) |>
#'   load_starting_points("Column") |>
#'   load_starting_points("Battery", ammunition = 2)
#' supply_units(crusader, "axis", "C4210")
#' game_log(crusader, 2)
motorization_points <- function(light = 0, medium = 0, heavy = 0) medium + heavy + 0 * light

#' @rdname motorization_points
#' @export
motorization_rate <- function(medium = 0, heavy = 0, air = FALSE) if (air) medium + heavy else medium

#' @rdname motorization_points
#' @export
starting_supply_units <- function(points = 100, air_facility = FALSE) {
  depots <- if (air_facility) points %/% 50 else 0
  tibble(depots = depots, regular = (points - 50 * depots) %/% 30, spare = (points - 50 * depots) %% 30)
}

#' @rdname motorization_points
#' @export
attached_point_load <- function(points = 1, load = c("ammunition", "fuel")) points * c(ammunition = 1, fuel = 3)[[match.arg(load)]]

#' @rdname motorization_points
#' @export
load_starting_points <- function(state, unit, ammunition = 0, fuel = 0, depot = FALSE) {
  local_rulings(state)
  require_rule(setup_is_open(state) && !state$options$logistics, "59.66", "Motorization points are loaded before play begins, in a game without logistics.")
  me <- unit_in_play(state, unit)
  if (me$category == "truck") {
    field <- state$options$air && air_facility_at(state, me$hex, me$side)
    require_rule(field || !depot, "59.66", "Depots start only on motorization points at an air facility, with the air game.")
    kind <- if (depot) "depot" else "supply unit"
    limits <- supply_unit_limits(kind)
    full <- starting_supply_units(motorization_points(me$light, me$medium, me$heavy), depot)
    require_rule(if (depot) full$depots > 0 else full$regular > 0, "59.66", paste("A", kind, "takes", limits$motorization, "unattached motorization points in the hex."))
    require_rule(supply_stack_ok(state, me$hex, kind), "32.14", paste("Too many supply units in", me$hex))
    medium <- min(me$medium, limits$motorization)
    state <- set_units(state, me$unit_id, medium = me$medium - medium, heavy = me$heavy - (limits$motorization - medium)) |>
      new_supply_unit(me$hex, me$side, kind, limits$ammunition, limits$fuel, limits$motorization) |>
      note("59.66", limits$motorization, " motorization points of ", me$name, " start with a ", kind)
    if (sum(trucks_of(state, me$unit_id)) <= 0) state <- leave_play(state, me$unit_id)
    return(state)
  }
  load <- c(ammunition = ammunition, fuel = fuel) + c(get_mark(state, me$unit_id, "starting ammunition"), get_mark(state, me$unit_id, "starting fuel"))
  taken <- load[["ammunition"]] / attached_point_load(1, "ammunition") + load[["fuel"]] / attached_point_load(1, "fuel")
  require_rule(all(c(ammunition, fuel) >= 0) && taken <= empty_points(state, me$unit_id) + 1e-9, "59.66",
               paste(me$name, "has", empty_points(state, me$unit_id), "motorization points that carry no men or guns."))
  state |>
    set_mark(me$unit_id, "starting ammunition", load[["ammunition"]], "game") |>
    set_mark(me$unit_id, "starting fuel", load[["fuel"]], "game") |>
    note("59.66", me$name, " starts with ", ammunition, " ammunition and ", fuel, " fuel on its motorization points")
}

empty_points <- function(state, id) {
  trucks <- trucks_of(state, id)
  points <- motorization_points(trucks[["light"]], trucks[["medium"]], trucks[["heavy"]])
  if (points <= 0) return(0)
  carried <- filter(strength_in(state, keep(with_attached(state, id), \(one) one == id || sum(trucks_of(state, one)) == 0)), is.na(.data$bar))
  toe <- c(infantry = sum(carried$toe[carried$class == "infantry"]), artillery = sum(carried$toe[carried$class %in% c("artillery", "anti-tank")]),
           aa = sum(carried$toe[carried$class == "anti-air"]))
  floor_safe(max(0, points - sum(toe / map_dbl(names(toe), \(cargo) truck_load("medium", cargo)))))
}

use_starting_load <- function(state, ids, kind, amount) {
  for (id in ids) {
    part <- min(amount, get_mark(state, id, paste("starting", kind)))
    if (part <= 0) next
    amount <- amount - part
    state <- set_mark(state, id, paste("starting", kind), get_mark(state, id, paste("starting", kind)) - part, "game") |>
      note("59.66", unit_of(state, id)$name, " uses ", part, " of its starting ", kind)
  }
  list(state = state, left = amount)
}

#' @rdname motorization_points
#' @export
loaded_points_may_detach <- function(loaded = TRUE, same_parent = FALSE) !loaded || same_parent

#' @rdname motorization_points
#' @export
setup_motorization <- function(state) {
  local_rulings(state)
  units <- filter(state$units, .data$active)
  if (nrow(units) == 0) return(tibble(side = character(), hex = character(), attached = numeric(), unattached = numeric()))
  at_field <- map2_lgl(units$hex, units$side, \(h, s) air_facility_at(state, h, s))
  convoy <- units$category == "truck"
  counted <- !(convoy & at_field & !state$options$air)
  units |>
    mutate(points = motorization_points(.data$light, .data$medium, .data$heavy) * .env$counted, convoy = .env$convoy) |>
    summarise(attached = sum(.data$points[!.data$convoy]), unattached = sum(.data$points[.data$convoy]), .by = c("side", "hex")) |>
    filter(.data$attached + .data$unattached > 0)
}

stage_number <- function(turn, stage) 3 * (turn - 1) + stage

clock_stage <- function(state) stage_number(state$clock$turn, min(max(state$clock$stage, 1), 3))

#' Special rules of the scenarios
#'
#' `scenario_rules()` lists the special rules of a scenario that open, close or
#' limit an action, each with the stages it lasts. `scenario_allows()` answers for
#' a game whether an action is open now, and `require_scenario()` stops with the
#' case if it is not. The actions are:
#'
#' * `"refit"`: no Italian refitting before the second stage (60.32); planes not
#'   refitted are not readied in the first stage of El Alamein (63.43).
#' * `"plane maintenance"`: none in the first stage of any scenario (59.36).
#' * `"fleet"`: Commonwealth warships stay in port until game-turn 2 (60.45, where
#'   the errata keep the first paragraph only) or game-turn 27 (61.37).
#' * `"replacements"`: none for the Commonwealth before November 1940 (60.47) nor
#'   for March 1941 (61.38), none before game-turn 105 at El Alamein (63.38) and
#'   none at all in the Last Chance (63.38, 63.47).
#' * `"reinforcements"`: none in the Last Chance (63.47); otherwise by the track
#'   (60.37, 60.47, 61.38, 61.45, 62.38, 63.38).
#' * `"axis convoy"`: none in the first game-turn of the Desert Fox (61.44).
#' * `"malta attack"`: only in the Long Retreat among the El Alamein scenarios
#'   (63.46); at the first availability level in the Italian scenarios (60.36).
#' * `"malta construction"`: from October 1940 (60.46) or the second game-turn of
#'   the scenario (61.34).
#' * `"repair"`: the vehicles broken down in Alexandria wait until the second
#'   stage of Crusader (62.32).
#' * `"flotilla"`: the Italian 10th Light Flotilla raids Alexandria from December
#'   1941 in Crusader (62.37) and not at all at El Alamein (63.5).
#' * `"raid on rommel"`: not at El Alamein (63.5); free in the campaign (64.51).
#'
#' `convoy_lanes_allowed()` gives the lanes the Italian player may plan at the
#' start (60.37) and those of [convoy_lanes()] later. `scenario_initiative()` gives the side that holds the initiative
#' without a roll: the Italians in game-turn 1 (60.6), the Axis to the end of
#' game-turn 27 (61.5), the Commonwealth in the first stage of Crusader (62.7) and
#' the Axis in the first stage of El Alamein (63.6), unless the players choose to
#' roll; the campaign follows its starting point (64.4). `apply_scenario_initiative()`
#' sets it in a game. `scenario_over()` tells whether the last stage has been
#' played (60.22, 60.23, 61.2, 62.2, 63.2, 64.2).
#'
#' @param name Name of a scenario.
#' @param state A game started with [scenario_game()].
#' @param action One of the actions above.
#' @param side Side, or nation for `"refit"`.
#' @param turn,stage Game-turn and operations stage; those of the game if `NULL`.
#' @param roll_instead Whether the players roll in the first stage of Crusader or
#'   El Alamein (62.7, 63.6).
#'
#' @returns A tibble, logicals, lane numbers, a side or a game.
#' @family scenarios
#' @export
#' @examples
#' scenario_rules("The Race for Tobruk")
#' game <- scenario_game("Graziani's Offensive")
#' scenario_allows(game, "fleet")
#' scenario_initiative(game)
#' scenario_over(game)
#' # The Commonwealth fleet stays in port in game-turn 1
#' tryCatch(require_scenario(game, "fleet", "commonwealth"),
#'   rule_violation = function(cnd) conditionMessage(cnd))
#' convoy_lanes_allowed("Graziani's Offensive", turn = 1)
#' game_log(apply_scenario_initiative(game), 1)[, c("case", "text")]
scenario_rules <- function(name = "Graziani's Offensive") {
  listed <- scenario_list()
  row <- listed[match(name, listed$name), ]
  group <- scenario_group(name)$group
  first <- stage_number(row$start_turn, row$start_stage)
  last <- stage_number(row$end_turn, row$end_stage)
  rule <- function(case, action, side, from, to) tibble(case = case, action = action, side = side, closed_from = from, closed_to = to)
  common <- rule("59.36", "plane maintenance", NA, first, first)
  own <- switch(
    as.character(group),
    `1` = bind_rows(
      rule("60.32", "refit", "Italian", first, first),
      rule("60.45", "fleet", "commonwealth", first, stage_number(1, 3)),
      if (name != "Full campaign") rule("60.47", "replacements", "commonwealth", first, stage_number(date_turn(1940, 11, 1), 1) - 1),
      rule("60.46", "malta construction", "commonwealth", first, stage_number(date_turn(1940, 10, 1), 1) - 1)
    ),
    `2` = bind_rows(
      rule("61.37", "fleet", "commonwealth", first, stage_number(26, 3)),
      rule("61.38", "replacements", "commonwealth", first, stage_number(date_turn(1941, 4, 1), 1) - 1),
      rule("61.44", "axis convoy", "axis", first, stage_number(26, 3)),
      rule("61.34", "malta construction", "commonwealth", first, stage_number(26, 3))
    ),
    `3` = bind_rows(
      rule("62.32", "repair", "commonwealth", first, first),
      rule("62.37", "flotilla", "axis", first, stage_number(date_turn(1941, 12, 1), 1) - 1)
    ),
    `4` = bind_rows(
      rule("63.43", "refit", "German", first, first),
      rule("63.5", "flotilla", "axis", first, last),
      rule("63.5", "raid on rommel", "commonwealth", first, last),
      rule("63.38", "replacements", "commonwealth", first, if (name == "The Last Chance") last else stage_number(105, 1) - 1),
      if (name == "The Last Chance") bind_rows(rule("63.47", "replacements", "axis", first, last), rule("63.47", "reinforcements", "axis", first, last),
                                                 rule("63.38", "reinforcements", "commonwealth", first, last), rule("63.46", "malta attack", "axis", first, last))
    )
  )
  bind_rows(common, own) |> mutate(side = as.character(.data$side))
}

#' @rdname scenario_rules
#' @export
scenario_allows <- function(state, action = "fleet", side = NULL, turn = NULL, stage = NULL) {
  local_rulings(state)
  if (is.na(state$options$scenario)) return(TRUE)
  now <- if (is.null(turn)) clock_stage(state) else stage_number(turn, stage %||% 1)
  closed <- filter(scenario_rules(state$options$scenario), .data$action == .env$action, is.null(.env$side) | is.na(.data$side) | .data$side %in% .env$side,
                   .data$closed_from <= .env$now, .data$closed_to >= .env$now)
  nrow(closed) == 0
}

#' @rdname scenario_rules
#' @export
require_scenario <- function(state, action = "fleet", side = NULL) {
  local_rulings(state)
  if (is.na(state$options$scenario)) return(invisible(state))
  now <- clock_stage(state)
  closed <- filter(scenario_rules(state$options$scenario), .data$action == .env$action, is.null(.env$side) | is.na(.data$side) | .data$side %in% .env$side,
                   .data$closed_from <= .env$now, .data$closed_to >= .env$now)
  require_rule(nrow(closed) == 0, c(closed$case, "59.12")[1], paste0("The scenario does not allow ", action, " in this stage."))
  invisible(state)
}

#' @rdname scenario_rules
#' @export
convoy_lanes_allowed <- function(name = "Graziani's Offensive", turn = 1) {
  group <- scenario_group(name)$group
  if (group == 1 && turn <= date_turn(1940, 9, 4)) return(c(2, 3, 6))
  if (group == 2 && turn == 26) return(numeric())
  convoy_lanes(turn)$lane
}

#' @rdname scenario_rules
#' @export
scenario_initiative <- function(state, roll_instead = FALSE) {
  local_rulings(state)
  if (is.na(state$options$scenario)) return(NA_character_)
  group <- state$options$setup_group %||% state$options$group
  turn <- state$clock$turn
  first <- clock_stage(state) == stage_number(state$options$start[1], state$options$start[2])
  if (group == 1 && turn == 1) return("axis")
  if (group == 2 && turn <= 27) return("axis")
  if (group == 3 && first && !roll_instead) return("commonwealth")
  if (group == 4 && first && !roll_instead) return("axis")
  NA_character_
}

#' @rdname scenario_rules
#' @export
apply_scenario_initiative <- function(state, roll_instead = FALSE) {
  local_rulings(state)
  side <- scenario_initiative(state, roll_instead)
  if (is.na(side)) return(state)
  group <- state$options$setup_group %||% state$options$group
  state$clock$initiative <- side
  note(state, c("60.6", "61.5", "62.7", "63.6")[group], side, " holds the initiative by the scenario")
}

#' @rdname scenario_rules
#' @export
scenario_over <- function(state) {
  local_rulings(state)
  if (is.null(state$options$end)) return(FALSE)
  state$clock$turn > state$options$end[1] || (state$clock$turn == state$options$end[1] && state$clock$stage > state$options$end[2])
}

#' Replacements and forces the scenarios change
#'
#' `scenario_replacement_points()` changes a listed number of replacement points:
#' to 10% rounded up for the Commonwealth (63.38) and to 5% rounded down for the
#' Axis (63.47) in the Long Retreat, where infantry and truck production stay as
#' listed. `tripoli_release()` gives the Axis points that may leave Tripoli: a
#' quarter in the stage after game-turn 105, stage 3, if the Axis holds Tobruk,
#' Bardia or Mersa Matruh then, and a quarter of all points, by kind and rounded
#' up, in game-turn 108, stage 1 (63.47). `share_in_italy_ok()` limits the Axis
#' air force in Italy and Sicily to a tenth (63.46). `short_campaign_pool()`
#' adjusts the production of the campaign that starts with Rommel: the German
#' chart and the Commonwealth truck and infantry tables stay, Axis truck
#' production is cut to fixed totals, the Italian points that could be planned
#' through game-turn 24 lose half, rounded up, except 60 light tank points,
#' and nine Commonwealth items are reduced to fixed numbers (64.53, 64.54).
#' `scenario_extras()` lists forces and limits that have no counter in a game:
#' the armored cars of 60.31, the fleet (60.45, 61.37, 62.37, 63.36), Malta
#' (60.46, 61.34, 62.36, 63.37), pilots and ground support units as the scenario
#' lists them (59.31, 60.32, 60.42,
#' 61.33, 61.42, 62.33, 62.43, 63.33, 63.43), coastal shipping (59.54, 60.35,
#' 62.46, 63.45) and what must be planned before play (60.37, 61.44, 62.47, 63.38).
#'
#' @param name Name of a scenario.
#' @param side Side.
#' @param listed Points listed in the production chart.
#' @param item Kind of item, as the chart names it.
#' @param points Points in Tripoli.
#' @param turn,stage Game-turn and stage.
#' @param holds_port Whether the Axis held Tobruk, Bardia or Mersa Matruh at the
#'   end of game-turn 105.
#' @param in_italy,total Planes in Italy and Sicily and in all.
#' @param nation Nation.
#' @param through_turn_24 Whether the points could be planned through game-turn 24.
#'
#' @returns Numbers, a logical or a tibble.
#' @family scenarios
#' @export
#' @examples
#' scenario_replacement_points("The Long Retreat", "commonwealth", 35)
#' scenario_replacement_points("The Long Retreat", "axis", 35)
#' tripoli_release(c(9, 4), turn = 106, stage = 1, holds_port = TRUE)
#' share_in_italy_ok(12, 100)
#' short_campaign_pool("Matilda", 60)
#' scenario_extras("Graziani's Offensive")
scenario_replacement_points <- function(name = "The Long Retreat", side = "commonwealth", listed = 10, item = "tank") {
  group <- scenario_group(name)$group
  if (name == "The Last Chance") return(0 * listed)
  if (group != 4 || side == "commonwealth" && str_detect(item, stringr::regex("infantry|truck", ignore_case = TRUE))) return(listed)
  if (side == "commonwealth") ceiling(listed * 0.1 - 1e-9) else floor(listed * 0.05 + 1e-9)
}

#' @rdname scenario_replacement_points
#' @export
tripoli_release <- function(points = 0, turn = 106, stage = 1, holds_port = FALSE) {
  if (turn == 108 && stage == 1) return(ceiling(points * 0.25 - 1e-9))
  if (turn == 106 && stage == 1 && holds_port) return(floor(points * 0.25 + 1e-9))
  0 * points
}

# 63.47: in The Long Retreat Axis replacement points stay in Tripoli until a share of each type is released.
release_from_tripoli <- function(state) {
  now <- current_step(state)
  if (!state$options$scenario %in% "The Long Retreat" || tripoli_release(100, state$clock$turn, now$stage, TRUE) == 0) return(state)
  ports <- any(map_lgl(c("Tobruk", "Bardia", "Mersa Matruh"), \(place) holds(state, place, "axis")))
  waiting <- pick_rows(state$units, which(state$units$active & state$units$side == "axis" & state$units$category == "replacement" & state$units$hex == "Tripoli"))
  waiting <- waiting[get_mark(state, waiting$unit_id, "released from Tripoli") == 0, ]
  points <- filter(state$strength, .data$unit_id %in% waiting$unit_id, .data$toe > 0)
  for (model in unique(points$model)) {
    lots <- points[points$model == model, ]
    free <- tripoli_release(sum(lots$toe), state$clock$turn, now$stage, ports)
    for (i in seq_len(nrow(lots))) {
      part <- min(free, lots$toe[i])
      if (part <= 0) next
      free <- free - part
      id <- lots$unit_id[i]
      if (part < lots$toe[i]) {
        me <- unit_of(state, id)
        state <- lose_toe(state, id, part) |>
          add_custom_unit(paste(me$nation, model, "points", nrow(state$units) + 1), me$nation, "Tripoli", mutate(select(lots[i, ], -"unit_id"), toe = part), "replacement", 0, basic_morale = -3)
        id <- tail(state$units$unit_id, 1)
        state <- set_units(state, id, training = me$training)
      }
      state <- set_mark(state, id, "released from Tripoli", 1, "game") |>
        note("63.47", part, " ", model, " points may leave Tripoli")
    }
  }
  state
}

require_tripoli_release <- function(state, ids) {
  if (!state$options$scenario %in% "The Long Retreat") return(invisible(state))
  units <- pick_rows(state$units, match(ids, state$units$unit_id))
  held <- units$category == "replacement" & units$side == "axis" & units$hex == "Tripoli" & get_mark(state, ids, "released from Tripoli") == 0
  require_rule(!any(held), "63.47", paste(paste(units$name[held], collapse = ", "), "must stay in Tripoli."))
  invisible(state)
}

#' @rdname scenario_replacement_points
#' @export
share_in_italy_ok <- function(in_italy = 0, total = 100) in_italy <= 0.1 * total + 1e-9

#' @rdname scenario_replacement_points
#' @export
short_campaign_pool <- function(item = "Matilda", listed = 0, nation = "Commonwealth", through_turn_24 = TRUE) {
  changes <- scenarios[[5]]$short_campaign_adjustments
  if (nation == "Commonwealth") {
    fixed <- changes$commonwealth_production_reduced_to
    names(fixed) <- recode_production(names(fixed))
    item <- recode_production(item)
    return(if (item %in% names(fixed)) min(listed, as.numeric(fixed[[item]])) else listed)
  }
  trucks <- changes$axis_trucks
  if (item %in% paste(names(trucks), "trucks")) return(as.numeric(trucks[[str_remove(item, " trucks")]]))
  if (nation == "Italian" && through_turn_24) {
    if (str_detect(item, "CV")) return(max(60, floor(listed / 2)))
    return(floor(listed / 2))
  }
  listed
}

# 64.54 writes nine items differently from the production chart.
recode_production <- function(item) {
  chart <- c(`Armored Car/Armored Recce` = "Armored recce/armored car", `25-pdr` = "25-pounder", `2-pdr AT` = "2-pounder", `Mk VI Light` = "Mark VI Light",
             A9 = "A9 Cruiser", A10 = "A10 Cruiser", A13 = "A13 Cruiser")
  coalesce(unname(chart[item]), item)
}

#' @rdname scenario_replacement_points
#' @export
scenario_extras <- function(name = "Graziani's Offensive") {
  group <- scenario_group(name)
  number <- group$group
  flat <- function(x) if (is.null(x)) NA_character_ else paste(names(unlist(x)), unlist(x), collapse = "; ")
  rows <- function(case, side, what, value) tibble(case = case, side = side, what = what, value = value)
  cases <- function(...) c(...)[number]
  out <- map(c("axis", "commonwealth"), \(side) {
    own <- group[[side]]
    axis <- side == "axis"
    bind_rows(
      rows(if (axis) cases("60.32", "61.42", "62.43", "63.43") else cases("60.42", "61.33", "62.33", "63.33"), side, "pilots", flat(own$air$pilots)),
      rows(if (axis) cases("60.32", "61.42", "62.43", "63.43") else cases("60.42", "61.33", "62.33", "63.33"), side, "ground support units", flat(own$air$sgsu)),
      if (!axis) rows(cases("60.45", "61.37", "62.37", "63.36"), side, "fleet", flat(own$fleet)),
      if (!axis) rows(cases("60.46", "61.34", "62.36", "63.37"), side, "Malta", flat(own$malta[setdiff(names(own$malta), "planes_total_refitted")])),
      if (axis) rows(cases("60.35", "59.54", "62.46", "63.45"), side, "coastal shipping", c("all, empty, in Tripoli", "all, empty", "all, empty, at ports of maps A to C", "all, empty, at ports from Tobruk to Tripoli")[number])
    )
  }) |> list_rbind()
  planned <- switch(
    as.character(number),
    `1` = bind_rows(rows("60.37", "axis", "plan before play", "convoys for the rest of September 1940, lanes 2, 3 and 6"),
                    rows("60.31", "axis", "Autoblinda 40", "2 points, each to a different unit or as trained replacements in Tobruk"),
                    rows("60.36", "axis", "Malta", "strategic attacks at availability level I")),
    `2` = rows("61.44", "axis", "plan before play", "convoys for game-turns 27 and 28; none in game-turn 26"),
    `3` = rows("62.47", "axis", "plan before play", "replacements for all stages of November 1941"),
    `4` = bind_rows(rows("63.38", "commonwealth", "plan before play", "replacements for game-turns 105 and 106"),
                    rows("63.46", "axis", "Italy and Sicily", "at most a tenth of the air force"))
  )
  filter(bind_rows(out, planned), !is.na(.data$value))
}

#' Release from Cairo and Alexandria
#'
#' In the scenarios that begin with Rommel's arrival the Commonwealth units in
#' Cairo and Alexandria are held back (61.38). None moves in game-turn 26. After
#' that one battalion may be released in each operations stage; the 22nd Guards
#' Brigade counts as one battalion and headquarters are free. The tank battalions
#' of the 7th Armored Division start with all tanks broken down (61.32) and are
#' released one in a stage, each when three quarters of its tanks are repaired.
#' From the first stage of April 1941 one battalion of that division that is not
#' a tank battalion may go as well, and the 18th Australian Brigade moves on top
#' of all this. `release_from_base()` releases a unit, `held_in_base()` tells
#' whether units are still held and `require_released()` stops a move of a unit
#' that is. `stage_events()` does what a scenario fixes for the start of a stage:
#' the tanks that join 42 RTR in game-turn 58 (62.32).
#'
#' @inheritSection game_actions Units out of play
#' @param state A game started with [scenario_game()].
#' @param unit Unit number or name.
#' @param units Unit numbers.
#'
#' @returns A game; `held_in_base()` a logical vector.
#' @family scenarios
#' @export
#' @examples
#' game <- scenario_game("The Race for Tobruk")
#' sum(held_in_base(game, game$units$unit_id))
#' # The Polish brigade sets up in Cairo and is held there
#' game <- place_setup(game, which(game$setup$unit == "Polish Bde"), "E1829")
#' tryCatch(require_released(game, "1st Polish Bn"),
#'   rule_violation = function(cnd) conditionMessage(cnd))
#' # From game-turn 27 one battalion is released in an operations stage
#' game$clock$turn <- 27
#' game <- release_from_base(game, "1st Polish Bn")
#' polish <- game$units$unit_id[game$units$name %in% c("1st Polish Bn", "2nd Polish Bn")]
#' held_in_base(game, polish)
#' game_log(game, 1)[, c("case", "text")]
#' # 42 RTR takes on its tanks in game-turn 58; scenario_game() takes more than five seconds
#' crusader <- scenario_game("Operation Crusader")
#' crusader$clock$turn <- 58
#' game_log(stage_events(crusader), 1)[, c("case", "text")]
release_from_base <- function(state, unit) {
  local_rulings(state)
  me <- unit_in_play(state, unit)
  require_rule(get_mark(state, me$unit_id, "held in base") == 1, "61.38", paste(me$name, "is not held in Cairo or Alexandria."))
  require_rule(state$clock$turn > 26, "61.38", "No unit in Cairo or Alexandria moves in game-turn 26.")
  family <- descendants(me$unit_id)
  guards <- str_detect(me$name, "22nd Guards Bde")
  ids <- if (guards) intersect(family, state$units$unit_id) else me$unit_id
  if (me$headquarters && !guards) {
    return(note(set_mark(state, ids, "held in base", 0, "game"), "61.38", me$name, " is free to leave"))
  }
  armored <- descendants(order_of_battle$unit_id[order_of_battle$name == "7th Armored Div HQ"])
  australians <- descendants(order_of_battle$unit_id[order_of_battle$name == "18th Aus Infantry Bde HQ"])
  slot <- if (me$unit_id %in% australians) {
    "free"
  } else if (me$unit_id %in% armored && me$category == "tank") {
    "tank release"
  } else if (me$unit_id %in% armored && state$clock$turn >= date_turn(1941, 4, 1) && get_mark(state, "commonwealth", "division release") == 0) {
    "division release"
  } else {
    "battalion release"
  }
  if (slot == "tank release") {
    need <- get_mark(state, me$unit_id, "tanks to repair")
    have <- sum(strength_in(state, me$unit_id)$toe)
    require_rule(need == 0 || have >= 0.75 * need - 1e-9, "61.38", paste0(me$name, " has ", have, " of ", need, " tank points repaired; three quarters are needed."))
  }
  if (slot != "free") {
    require_rule(get_mark(state, "commonwealth", slot) == 0, "61.38", "Only one battalion of this kind is released in an operations stage.")
    state <- set_mark(state, "commonwealth", slot, 1, "stage")
  }
  state |>
    set_mark(ids, "held in base", 0, "game") |>
    note("61.38", me$name, " is released from its base")
}

#' @rdname release_from_base
#' @export
held_in_base <- function(state, units) {
  local_rulings(state)
  get_mark(state, units, "held in base") == 1
}

#' @rdname release_from_base
#' @export
require_released <- function(state, unit) {
  local_rulings(state)
  me <- unit_of(state, unit)
  require_rule(!held_in_base(state, me$unit_id), "61.38", paste(me$name, "is held in Cairo or Alexandria until it is released."))
  invisible(state)
}

#' @rdname release_from_base
#' @export
stage_events <- function(state) {
  local_rulings(state)
  if (!3 %in% state$options$setup_group || state$clock$turn != 58 || get_mark(state, "game", "42 RTR joined") == 1) return(state)
  id <- order_of_battle$unit_id[match("42nd Royal Tank Regt", order_of_battle$name)]
  if (!id %in% state$units$unit_id) return(state)
  me <- unit_of(state, id)
  if (state$clock$stage == 1 && get_mark(state, id, "moved in last stage") > 0) return(state)
  row <- which(state$strength$unit_id == id & state$strength$model == "Matilda Mk.II")
  state <- if (length(row) > 0) {
    state$strength$toe[row[1]] <- state$strength$toe[row[1]] + 7
    state
  } else {
    state$strength <- bind_rows(state$strength, mutate(strength_of("Matilda Mk.II", 7, "Commonwealth", state$clock$turn), unit_id = id, .before = 1))
    state
  }
  state |>
    set_units(id, max_toe = max(me$max_toe, sum(strength_in(state, id)$toe))) |>
    set_mark("game", "42 RTR joined", 1, "game") |>
    note("62.32", "42 RTR takes on 7 Matilda points")
}

infantry_division_hosts <- function(state, side) {
  sheet <- order_of_battle$sheet[match(state$units$unit_id, order_of_battle$unit_id)]
  state$units[state$units$side == side & state$units$stacking >= 5 & state$units$nation == "Italian" & on_map(state$units$hex) &
                !str_detect(coalesce(sheet, ""), "Armored|Tank"), ]
}

setup_candidates <- function(state, entry, strict = TRUE) {
  line <- state$setup[entry, ]
  area <- setup_area(line$at)
  near <- switch(
    area$kind,
    hex = ,
    hexes = area$hexes,
    within = unique(unlist(map(area$centre, \(centre) hex_ring(centre, area$radius)))),
    between = hex_ring(area$ends[1], hex_distance(area$ends[1], area$ends[2]) + 2),
    triangle = hex_ring(area$corners[1], max(hex_distance(area$corners[1], area$corners[-1])) + 1),
    maps = state$map$hexes$hex,
    with = unique(infantry_division_hosts(state, line$side)$hex),
    beside = unique(filter(state$units, .data$active, .data$side == line$side, .data$nation == area$nation, on_map(.data$hex))$hex),
    character()
  )
  foes <- unique(filter(state$units, .data$active, .data$side != line$side)$hex)
  near <- setdiff(intersect(hex_id(near), state$map$hexes$hex), foes)
  if (strict && area$kind == "between" && area$apart > 0 && length(near) > 0) {
    same <- unlist(state$setup$units[state$setup$at %in% line$at & seq_len(nrow(state$setup)) != entry])
    others <- unique(filter(state$units, .data$side == line$side, on_map(.data$hex), .data$unit_id %in% same)$hex)
    if (length(others) > 0) near <- near[map_dbl(near, \(hex) min(hex_distance(rep(hex, length(others)), others))) > area$apart]
  }
  near[setup_hex_ok(area, near, state$map)]
}

setup_gather <- function(state, head) {
  me <- unit_of(state, head)
  own <- unlist(state$setup$units[map_lgl(state$setup$units, \(units) me$unit_id %in% units)])
  mates <- filter(state$units, .data$hex == me$hex, is.na(.data$attached_to), .data$unit_id %in% own, .data$unit_id != me$unit_id)$unit_id
  for (id in mates) state <- setup_attach(state, id, me$unit_id)
  state
}

setup_fill <- function(state, entry, hexes, groups, sizes) {
  placed <- tibble(entry = integer(), hex = character(), units = integer())
  attempt <- function(game, hex, ids) tryCatch(place_setup(game, entry, hex, ids), rule_violation = function(refused) NULL)
  for (hex in hexes) {
    if (length(groups) == 0) break
    room <- stacking_limit(state$map$hexes$terrain[match(hex, state$map$hexes$hex)]) - stack_points(state, hex)
    take <- integer()
    for (g in seq_along(groups)) {
      if (sizes[g] <= room) {
        take <- c(take, g)
        room <- room - sizes[g]
      }
    }
    if (length(take) == 0) next
    after <- attempt(state, hex, unlist(groups[take]))
    if (is.null(after) && length(take) > 1) {
      fitted <- integer()
      for (g in take) {
        one <- attempt(state, hex, groups[[g]])
        if (!is.null(one)) {
          state <- one
          fitted <- c(fitted, g)
        }
      }
      take <- fitted
    } else if (is.null(after)) {
      take <- integer()
    } else {
      state <- after
    }
    if (length(take) == 0) next
    placed <- bind_rows(placed, tibble(entry = entry, hex = hex, units = length(unlist(groups[take]))))
    groups <- groups[-take]
    sizes <- sizes[-take]
  }
  list(state = state, placed = placed, groups = groups, sizes = sizes)
}

place_free_setup <- function(state) {
  waiting <- which(!state$setup$placed & lengths(state$setup$units) > 0)
  made <- tibble(entry = integer(), hex = character(), units = integer(), loose = logical(), attached = logical())
  choice <- map_int(waiting, \(entry) length(setup_candidates(state, entry)))
  for (entry in waiting[order(state$setup$area[waiting] %in% c("with", "beside"), choice)]) {
    line <- state$setup[entry, ]
    area <- setup_area(line$at)
    hexes <- setup_candidates(state, entry)
    hexes <- hexes[sample.int(length(hexes))]
    ids <- setdiff(line$units[[1]], state$units$unit_id)
    lead <- intersect(c(line$unit_id, line$attached[[1]]), ids)
    rest <- setdiff(ids, lead)
    rows <- cached_units(ids, state$clock$turn)$units
    weight <- function(unit) rows$stacking[match(unit, rows$unit_id)]
    rest <- rest[order(-weight(rest))]
    groups <- c(if (length(lead) > 0) list(lead), as.list(rest))
    sizes <- map_dbl(groups, \(group) weight(group[1]))
    if (area$kind == "with") {
      hosts <- filter(infantry_division_hosts(state, line$side), .data$hex %in% hexes)
      for (hex in hexes) {
        joined <- tryCatch(place_setup(setup_gather(state, hosts$unit_id[match(hex, hosts$hex)]), entry, hex), rule_violation = function(refused) NULL)
        if (is.null(joined)) next
        state <- joined
        made <- bind_rows(made, tibble(entry = entry, hex = hex, units = length(ids), attached = TRUE))
        break
      }
      next
    }
    if (str_detect(line$at, "about equally")) {
      load <- stats::setNames(rep(0, length(hexes)), hexes)
      for (g in seq_along(groups)) {
        step <- setup_fill(state, entry, names(load)[order(load)], groups[g], sizes[g])
        state <- step$state
        made <- bind_rows(made, step$placed)
        load[step$placed$hex] <- load[step$placed$hex] + sizes[g]
      }
      next
    }
    best <- list(state = state, placed = NULL, groups = groups, sizes = sizes, first = NULL, anchor = NA_character_)
    for (start in seq_len(min(3, length(hexes)))) {
      first <- setup_fill(state, entry, c(hexes[start], hexes[-start]), groups[1], sizes[1])
      anchor <- c(first$placed$hex, hexes[start])[1]
      near <- hexes[order(hex_distance(rep(anchor, length(hexes)), hexes))]
      later <- setup_fill(first$state, entry, near, c(first$groups, groups[-1]), c(first$sizes, sizes[-1]))
      if (length(later$groups) < length(best$groups)) best <- c(later, list(first = first$placed, anchor = anchor))
      if (length(best$groups) == 0) break
    }
    state <- best$state
    made <- bind_rows(made, best$first, best$placed)
    if (length(best$groups) > 0 && area$kind == "between" && area$apart > 0) {
      wider <- setup_candidates(state, entry, strict = FALSE)
      wider <- wider[sample.int(length(wider))]
      if (length(wider) > 0) {
        wider <- wider[order(hex_distance(rep(coalesce(best$anchor, wider[1]), length(wider)), wider))]
        best <- setup_fill(state, entry, wider, best$groups, best$sizes)
        state <- best$state
        made <- bind_rows(made, mutate(best$placed, loose = TRUE))
      }
    }
    head <- filter(state$units, .data$unit_id %in% line$unit_id, .data$headquarters, on_map(.data$hex))
    if (length(best$groups) == 0 || nrow(head) == 0) next
    left <- unlist(best$groups)
    gathered <- tryCatch(place_setup(setup_gather(state, head$unit_id), entry, head$hex, left, head$unit_id), rule_violation = function(refused) NULL)
    if (is.null(gathered)) next
    state <- gathered
    made <- bind_rows(made, tibble(entry = entry, hex = head$hex, units = length(left), attached = TRUE))
  }
  made <- summarise(made, units = sum(.data$units), loose = any(.data$loose %in% TRUE), attached = any(.data$attached %in% TRUE), .by = c("entry", "hex"))
  list(state = state, placement = mutate(made, side = state$setup$side[.data$entry], unit = state$setup$unit[.data$entry], at = state$setup$at[.data$entry], .after = "entry"))
}

#' Smoke test of a scenario
#'
#' `simulate_game()` sets up a scenario and plays a number of operations stages
#' through the whole sequence of play, with the logistics and air rules. In every
#' step [play_step()] asks a player for the orders of each side and carries them
#' out; the default [random_player()] draws them at random. The result counts the
#' orders tried and played for each step and action. After every stage and at the end it checks the invariants of
#' `game_invariants()`: unit numbers are unique, no strength below zero, no
#' supplies below zero, every unit in a hex of the map or in a named box, no hex
#' with units of both sides, the clock ahead of where it was, no more cargo than
#' the trucks have room for, no supplies with a unit out of play, no more planes
#' ready, fuelled or armed than a squadron has, and every case in the log known to [rules] or a section number.
#'
#' The game is played on [printed_map()], the terrain read from the map sheets.
#' `map = NULL` plays on `open_map()` instead: clear terrain around the starting
#' hexes, with the major cities of [locations], in patches that need not join.
#' With any other map the units that start outside it are set aside
#' before play and counted in `units`. The scenario's own rules are applied where the sequence has no call
#' for them yet: the initiative of [scenario_initiative()], the hold on units in
#' Cairo and Alexandria ([held_in_base()]) and [stage_events()].
#'
#' The set-up entries a scenario leaves to the player (no single printed hex) are
#' placed at random; `place_free = FALSE` leaves them off the map. Each is placed with [place_setup()],
#' which checks the area of the entry and the stacking limit (59.2), the distance
#' between the divisions of 61.41 and the host of the units of 62.41. The hex is
#' drawn at random, with the seed of the run, from the hexes of the entry's area
#' that are on the map and hold no enemy unit; on `open_map()` the hexes of
#' [map_hexes] stand in for the map. The entries with the fewest hexes to choose
#' from go first. An entry is kept together: its first unit goes to the hex
#' drawn, the others fill that hex and then the nearest hexes of the area as
#' stacking allows. What does not fit starts attached to the headquarters of the
#' entry in its hex, which 59.2 leaves free. Units listed "about equally" over
#' several hexes are dealt out so that the stacking points even out. The
#' divisions of 61.41 are first tried with every hex of one more than two hexes
#' from every hex of another, and only if that fails with their headquarters
#' alone that far apart, which is all [place_setup()] asks. The set-up rules name
#' no terrain a unit may not start in, no distance from the enemy and no rule on
#' who places first; the simulation asks only for a hex of the map without an
#' enemy unit. [setup_player()] then places the supplies, trucks, dumps, works and
#' planes that the scenario leaves to the players.
#'
#' Units due by the reinforcement track arrive in their stage (20.11): the
#' Commonwealth in Cairo, the Axis in Tripoli. When `max_units` leaves units out,
#' the same share of the reinforcements is played. The campaigns stop at
#' once when 64.71 or 64.72 is met.
#'
#' A long game can be played in pieces. A run stops at the end of an operations
#' stage and carries the game, the checks so far, its settings and the state of
#' the random number generator, so `simulate_game(resume = run, stages = n)` plays
#' `n` more stages and ends where one uninterrupted run with the same seed ends.
#' With `resume`, the scenario, seed, map, `moves`, `budget`, `max_units` and
#' `combat` are those of the earlier run and the arguments are not read, nor is
#' `place_free`, as the set-up is over. `stages` always counts the stages to play
#' in this call, so with `resume` it is the number to add and not the total; the
#' total so far is the `stages` of the result. With `file` the run is saved after every stage, so a
#' run that was cut off loses at most the stage it was in, and
#' `simulate_game(resume = file, stages = n, file = file)` takes it up again.
#'
#' @param name Name of a scenario.
#' @param stages Operations stages to play in this call, also with `resume`,
#'   where they are added to those played before; `Inf` plays to the last stage
#'   of the scenario.
#' @param seed Seed of the random choices and of the dice.
#' @param map A map such as [printed_map()], or `NULL` for `open_map()`.
#' @param moves How often a player may give the orders that repeat within a step,
#'   such as a move, a truck convoy, a barrage or a flight; `Inf` lets a player go
#'   on until it has no order left.
#' @param budget Capability points a moving unit may spend at most; the random
#'   player stops at half of the allowance of the unit in any case.
#' @param combat Whether barrages, anti-armor fire and close assaults are played.
#' @param logistics,air Whether the rules of the logistics and air games are in
#'   force. Without logistics the abstract supply rules of section 32 are.
#' @param player A function of a game, the name of an action and a side that
#'   returns a list of orders, see [play_step()].
#' @param max_units Units played, half for each side, chosen at random from the
#'   unattached units of the side that stand on the map or in an off-map box such
#'   as Tripoli; units attached to a chosen unit stay with it and the rest are
#'   left out and counted in `not_played`. The sequence of play takes longer with
#'   more units.
#' @param resume An earlier result of `simulate_game()`, or the path of a file
#'   one was saved to, to play on from; `NULL` starts a new game.
#' @param file Path of a file the run is saved to with [saveRDS()] after every
#'   operations stage, or `NULL` to save nothing.
#' @param version Name of a version of the game, see [versions()]. `settings`
#'   record it.
#' @param rulings Named list of choices on open points, as for [set_rulings()].
#'   The game records them, and `settings` holds the choice in force at every
#'   point (`rulings`), a hash of those that a function reads (`rules_hash`) and how many of them have
#'   which standing (`standings`, see [rulings()]). `simulate_game()` stops
#'   when rulings are in force that no game records.
#' @param place_free Whether the set-up entries without a printed hex are
#'   placed at random before play; `FALSE` leaves them off the map.
#' @param state A game.
#' @param since An earlier state of the same game, to check the clock against.
#' @param radius Hexes around each starting hex.
#'
#' @returns `simulate_game()` a list with `game`, `invariants` (one row for each
#'   check and stage), `units` (how many units of each side stand on the map, in a
#'   box, were set aside, left out or wait for free placement), `orders` (orders
#'   tried and played for each step and action, with the case that refused the
#'   others), `moves`,
#'   `combats` played and `refused` by the rules, units `arrived`, `stages` (played so far, over all pieces), `finished`, `result`
#'   (the outcome of [victory()] once the last stage is played), `ok`, `settings`,
#'   `rng` (the random number generator's state at the end of the last stage) and
#'   `placement` (with `place_free`, one row for each entry and hex: the units
#'   placed there, whether only the headquarters reading of 61.41 held and
#'   whether they start attached; otherwise `NULL`);
#'   `game_invariants()` a tibble; `open_map()` a map.
#' @family scenarios
#' @export
#' @examples
#' game <- game_new(example_map(), strict = FALSE) |>
#'   add_custom_unit("1 Test", "Commonwealth", "C2002", strength_of("Matilda Mk.II", 4))
#' game_invariants(game)
#' open_map(game, radius = 1)
#' run <- simulate_game("The Race for Tobruk", stages = 1, seed = 1, moves = 2, max_units = 20)
#' run$ok
#' run$units
#' run$orders
#' more <- simulate_game(resume = run, stages = 1)
#' more$stages
simulate_game <- function(name = "Graziani's Offensive", stages = 1, seed = 1, map = printed_map(), moves = 3, budget = Inf, max_units = Inf, combat = TRUE,
                          resume = NULL, file = NULL, place_free = TRUE, logistics = TRUE, air = TRUE, player = random_player, rulings = list(), version = "spi-1979") {
  if (length(active_rulings()) > 0) {
    abort(c("Rulings are set outside the game.", i = "Give them as `rulings`, so that the game records them."), class = "ambient_rulings")
  }
  dice <- if (exists(".Random.seed", envir = globalenv(), inherits = FALSE)) get(".Random.seed", envir = globalenv()) else NULL
  on.exit(if (is.null(dice)) rm(".Random.seed", envir = globalenv()) else assign(".Random.seed", dice, envir = globalenv()))
  run <- if (is.character(resume)) readRDS(resume) else resume
  if (is.null(run)) {
    set.seed(seed, "Mersenne-Twister", "Inversion", "Rejection")
    choices <- choice_stream()
    run <- simulation_start(name, seed, map, moves, budget, max_units, combat, place_free, logistics, air, choices, rulings, version)
  } else {
    assign(".Random.seed", run$rng, envir = globalenv())
    choices <- choice_stream(run$choices)
  }
  simulation_play(run, stages, file, player, choices)
}

choice_stream <- function(seed = NULL) {
  stream <- new.env(parent = emptyenv())
  if (is.null(seed)) {
    first <- sample.int(.Machine$integer.max, 1)
    dice <- get(".Random.seed", envir = globalenv())
    set.seed(first)
    seed <- get(".Random.seed", envir = globalenv())
    assign(".Random.seed", dice, envir = globalenv())
  }
  stream$seed <- seed
  stream
}

simulation_start <- function(name, seed, map, moves, budget, max_units, combat, place_free, logistics, air, choices, rulings = list(), version = "spi-1979", first = identity) {
  state <- scenario_game(name, map %||% example_map(), strict = TRUE, logistics = logistics, air = air, rulings = rulings, version = version)
  placement <- NULL
  tally <- NULL
  if (place_free) {
    if (is.null(map)) state$map <- open_ground(map_hexes$hex)
    free <- place_free_setup(state)
    state <- free$state
    placement <- free$placement
    ready <- setup_player(first(state), choices)
    state <- ready$state
    tally <- count_orders(ready$tally)
  }
  if (is.null(map)) state$map <- open_map(state)
  local_rulings(state)
  inside <- state$units$hex %in% state$map$hexes$hex
  boxed <- state$units$hex %in% boxes
  waiting <- state$setup[!state$setup$placed, ]
  units <- map(c("axis", "commonwealth"), \(side) {
    mine <- state$units$side == side
    tibble(side = side, on_map = sum(mine & inside), in_box = sum(mine & boxed), set_aside = sum(mine & !inside & !boxed),
           entries = sum(state$setup$side == side), entries_placed = sum(state$setup$placed & state$setup$side == side),
           entries_free = sum(waiting$side == side & lengths(waiting$units) > 0), entries_unmatched = sum(state$setup$side == side & lengths(state$setup$units) == 0))
  }) |> list_rbind()
  gone <- state$units$unit_id[!inside & !boxed]
  for (side in c("axis", "commonwealth")) {
    free <- state$units$unit_id[state$units$side == side & is.na(state$units$attached_to) & !state$units$unit_id %in% gone]
    share <- floor(max_units / 2)
    if (length(free) > share) {
      stay <- free[sample.int(length(free), share)]
      gone <- c(gone, setdiff(state$units$unit_id[state$units$side == side], with_attached(state, stay)))
    }
  }
  units$not_played <- map_int(units$side, \(side) sum(state$units$side == side & state$units$unit_id %in% gone)) - units$set_aside
  share <- set_names(map_dbl(units$side, \(side) mean(!state$units$unit_id[state$units$side == side] %in% gone)), units$side)
  state$units <- filter(state$units, !.data$unit_id %in% gone)
  state$strength <- filter(state$strength, !.data$unit_id %in% gone)
  state$supplies <- filter(state$supplies, !.data$holder %in% as.character(gone))
  state <- apply_scenario_initiative(state)
  state$options$play <- list(budget = budget, combat = combat, tries = moves)
  checks <- mutate(game_invariants(state), turn = state$clock$turn, stage = state$clock$stage, .before = 1)
  list(scenario = name, game = state, invariants = checks, units = units, orders = tally, moves = 0, combats = 0, refused = 0, arrived = 0, stages = 0, finished = FALSE, result = NULL, ok = all(checks$ok),
       settings = list(seed = seed, moves = moves, budget = budget, max_units = max_units, combat = combat, logistics = logistics, air = air, share = share,
                       version = state$version, rulings = resolved_rulings(state), rules_hash = rules_hash(resolved_rulings(state, played = TRUE), version_cells(state$version)), standings = table(rulings(state)$standing)),
       rng = get(".Random.seed", envir = globalenv()), choices = choices$seed, placement = placement)
}

count_orders <- function(made) summarise(made, tried = n(), played = sum(is.na(.data$case)), .by = c("step", "action", "case"))

simulation_play <- function(run, stages = 1, file = NULL, player = random_player, choices = choice_stream(run$choices)) {
  if (run$finished) return(run)
  state <- run$game
  local_rulings(state)
  steps <- sequence_of_play(state$options$logistics, state$options$air)
  key <- function(game) steps$key[game$clock$step]
  stamp <- function(found, game) mutate(found, turn = game$clock$turn, stage = game$clock$stage, .before = 1)
  last <- state$options$end
  over <- function(game) game$clock$turn == last[1] && game$clock$stage == last[2]
  target <- run$stages + stages
  resting <- run$stages > 0
  tally <- list()
  repeat {
    if (!resting) {
      at <- state$clock$step
      played <- play_step(state, player, run$settings$moves, choices)
      state <- played$state
      tally[[length(tally) + 1]] <- played$tally
      if (state$clock$step != at) next
      if (key(state) == "stage end") {
        run$stages <- run$stages + 1
        run$game <- state
        run$finished <- over(state) || (state$options$group == 5 && victory(state)$level %in% c("outright", "automatic"))
        run$ok <- all(run$invariants$ok)
        run$rng <- get(".Random.seed", envir = globalenv())
        run$choices <- choices$seed
        run <- add_orders(run, tally)
        tally <- list()
        if (run$finished) run$result <- victory(state)
        if (!is.null(file)) saveRDS(run, file)
        if (run$stages >= target || run$finished) break
      }
    }
    resting <- FALSE
    earlier <- state
    state <- advance(state)
    if (key(state) %in% c("initiative", "declaration")) state <- apply_scenario_initiative(state)
    if (key(state) == "arrival") {
      before <- nrow(state$units)
      state <- random_arrivals(state, run$settings$share)
      run$arrived <- run$arrived + nrow(state$units) - before
    }
    if (key(state) == "stage end") {
      state <- stage_events(state)
      run$invariants <- bind_rows(run$invariants, stamp(game_invariants(state, earlier), state))
    } else if (!clock_ahead(state, earlier)) {
      run$invariants <- bind_rows(run$invariants, tibble(turn = state$clock$turn, stage = state$clock$stage, check = "clock moves forward", ok = FALSE, detail = key(state)))
    }
  }
  run
}

# The orders of a stage join those of the stages before: tried and played for each step, action and case that refused it.
add_orders <- function(run, tally) {
  made <- bind_rows(tally)
  if (nrow(made) == 0) return(run)
  now <- count_orders(made)
  before <- if (is.null(run$orders)) now[0, ] else run$orders
  run$orders <- bind_rows(before, now) |> summarise(tried = sum(.data$tried), played = sum(.data$played), .by = c("step", "action", "case"))
  run$moves <- run$moves + sum(now$played[now$action %in% c("move_unit", "move_raider", "move_supply_unit", "off_map_move")])
  run$combats <- run$combats + sum(now$played[now$action %in% combat_actions])
  run$refused <- run$refused + sum(now$tried - now$played)
  run
}

random_arrivals <- function(state, share = c(axis = 1, commonwealth = 1)) {
  due <- filter(arrival_dates(state$options$scenario), .data$arrives_turn == state$clock$turn, .data$arrives_stage == current_step(state)$stage)
  side <- if_else(due$nation == "Commonwealth", "commonwealth", "axis")
  chosen <- due$unit_id[stats::runif(nrow(due)) < share[side]]
  landed <- arrive(state, units = chosen)
  place_arrivals(landed, setdiff(landed$units$unit_id, state$units$unit_id))
}

# 20.14 lands Commonwealth units at Cairo and the units named there at Alexandria; 20.76 lands replacement points in any
# hex of the two cities, where they train (17.32, 20.43). The player takes a hex with room. The limit counts at the end of
# a movement segment (9.14, 9.31) and units may move in the stage they land (20.12), so units without room wait in the city
# and march out in that segment. Points cannot, for they move in the truck convoy phase only (20.46), and take room first.
# A lot of points that fits in no hex of the two cities is divided among them, for each point may land in any of them.
place_arrivals <- function(state, landed) {
  cities <- map(list(hexes_of("Cairo"), hexes_of("Alexandria")), \(town) intersect(town, state$map$hexes$hex))
  new <- filter(state$units, .data$unit_id %in% landed, .data$active, .data$side == "commonwealth", is.na(.data$attached_to), .data$hex %in% unlist(cities))
  for (id in new$unit_id[order(new$category != "replacement", -new$stacking)]) {
    me <- unit_of(state, id)
    if (stack_ok(state, me$hex) || stack_points(state, me$hex, units = with_attached(state, id)) == 0) next
    town <- if (me$category == "replacement") unlist(cities) else unlist(keep(cities, \(town) me$hex %in% town))
    room <- detect(setdiff(town, me$hex), \(hex) stack_ok(set_units(state, with_attached(state, id), hex = hex), hex))
    if (is.null(room) && me$category == "replacement") state <- divide_points(state, id, setdiff(town, me$hex))
    if (is.null(room)) next
    state <- set_units(state, with_attached(state, id), hex = room) |>
      note(if (me$category == "replacement") "20.76" else "20.14", me$name, " lands in ", room)
  }
  state
}

# Points that a hex takes before it is over its limit, five to a stacking point (20.45); below zero, the points over it.
points_room <- function(state, hex) {
  here <- state$units$unit_id[state$units$active & state$units$hex == hex & state$units$category == "replacement"]
  points <- sum(strength_in(state, here)$toe)
  limit <- stacking_limit(state$map$hexes$terrain[match(hex, state$map$hexes$hex)])
  5 * (limit - stack_points(state, hex) + ceiling(points / 5)) - points
}

divide_points <- function(state, id, town) {
  me <- unit_of(state, id)
  for (hex in town) {
    lot <- strength_in(state, id)
    go <- min(points_room(state, hex), -points_room(state, me$hex), sum(lot$toe) - 1)
    if (go <= 0 || nrow(lot) != 1) next
    state$strength$toe[state$strength$unit_id == id] <- lot$toe - go
    lot$toe <- go
    state <- add_custom_unit(state, paste(str_remove(me$name, " \\d+$"), nrow(state$units) + 1), me$nation, hex, select(lot, -"unit_id"), "replacement", 0, basic_morale = me$basic_morale) |>
      note("20.76", go, " of the points of ", me$name, " land in ", hex)
  }
  state
}

clock_ahead <- function(state, since) {
  state$clock$turn > since$clock$turn || (state$clock$turn == since$clock$turn && state$clock$step > since$clock$step)
}

#' @rdname simulate_game
#' @export
game_invariants <- function(state, since = NULL) {
  local_rulings(state)
  both <- state$units |>
    filter(.data$active, on_map(.data$hex), .data$category != "raider") |>
    summarise(sides = dplyr::n_distinct(.data$side), .by = "hex") |>
    filter(.data$sides > 1)
  placed <- state$units$hex %in% state$map$hexes$hex | state$units$hex %in% c(boxes, "Germany") | commando_kind(state$units$name) %in% "Layforce" & state$units$hex == "Alexandria" | str_starts(state$units$hex, "in transit")
  stock <- unlist(state$supplies[c("ammunition", "fuel", "stores", "water")])
  sections <- as.character(unique(rules$section))
  cargo <- state$supplies[state$supplies$kind %in% c("cargo", "load") & rowSums(state$supplies[supply_goods]) > 0, ]
  holders <- match(cargo$holder, state$units$unit_id)
  gone <- cargo$holder[!state$units$active[holders] %in% TRUE]
  carriers <- setdiff(unique(cargo$holder[cargo$kind == "cargo"]), gone)
  heavy <- carriers[map_dbl(as.integer(carriers), \(id) truck_use(state, id)) > 1 + 1e-9]
  planes <- state$planes[pmax(state$planes$refitted, state$planes$fuelled, state$planes$armed) > state$planes$count, ]
  # 9.14, 9.31: stacking counts at the end of a movement segment, so points repaired after it wait for the next one.
  waiting <- state$units$unit_id[state$units$category == "replacement"]
  waiting <- waiting[get_mark(state, waiting, "repaired") == repair_stage_index(state)]
  crowded <- crowded_hexes(set_units(state, waiting, active = FALSE))
  known <- state$log$case %in% c(rules$id, names(charts), sentences$rule_id) | str_remove(state$log$case, "\\.0$") %in% sections
  tribble(
    ~check, ~ok, ~detail,
    "unit numbers are unique", !anyDuplicated(state$units$unit_id), paste(state$units$unit_id[duplicated(state$units$unit_id)], collapse = ", "),
    "no strength below zero", all(state$strength$toe >= 0), paste(unique(state$strength$unit_id[state$strength$toe < 0]), collapse = ", "),
    "no supplies below zero", all(stock >= 0), paste(state$supplies$hex[rowSums(state$supplies[c("ammunition", "fuel", "stores", "water")] < 0) > 0], collapse = ", "),
    "units on the map or in a box", all(placed), paste(head(unique(state$units$hex[!placed]), 10), collapse = ", "),
    "one side in a hex", nrow(both) == 0, paste(both$hex, collapse = ", "),
    "stacking limits hold", length(crowded) == 0, paste(crowded, collapse = ", "),
    "clock moves forward", is.null(since) || clock_ahead(state, since), paste("game-turn", state$clock$turn, "step", state$clock$step),
    "cargo fits its trucks", length(heavy) == 0, paste(heavy, collapse = ", "),
    "no supplies with a unit out of play", length(gone) == 0, paste(gone, collapse = ", "),
    "no more planes ready than there are", nrow(planes) == 0, paste(planes$squadron, collapse = ", "),
    "logged cases are known", all(known), paste(unique(state$log$case[!known]), collapse = ", ")
  )
}

#' @rdname simulate_game
#' @export
open_map <- function(state, radius = 2) {
  starts <- unique(state$units$hex[on_map(state$units$hex)])
  if (length(starts) == 0) return(example_map())
  hexes <- unique(unlist(map(starts, \(h) c(h, unlist(map(seq_len(radius), \(r) hex_ring(h, r)))))))
  open_ground(hexes[on_map(hexes)])
}

open_ground <- function(hexes) {
  cities <- hex_id(unlist(locations$hex[locations$major_city %in% TRUE]))
  cities <- cities[nzchar(cities)]
  campaign_map(tibble(hex = hexes, terrain = if_else(hexes %in% cities, "major city", "clear"), place = if_else(hexes %in% cities, "major city", NA_character_),
                      region = "open map, not the game map"))
}
