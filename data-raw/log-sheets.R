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

usethis::use_data(log_sheets, log_sheet_fields, overwrite = TRUE, compress = "xz")
