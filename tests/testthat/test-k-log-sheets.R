test_that("4.5: the 13 printed forms fall in the groups of 4.52 to 4.55", {
  expect_equal(nrow(log_sheets), 13)
  expect_false(anyDuplicated(log_sheets$form) > 0)
  expect_setequal(log_sheets$form, log_sheet_fields$form)
  expect_equal(c(table(log_sheets$case)), c("4.52" = 4, "4.53" = 3, "4.54" = 2, "4.55" = 4))
  expect_true(all(log_sheets$case %in% rules$id))
})

test_that("4.52: the division and brigade forms have the printed number of unit boxes", {
  boxes <- table(log_sheet_fields$form[log_sheet_fields$kind == "unit_boxes"])
  expect_equal(c(boxes), c(armored_division = 28, brigade = 12, infantry_division = 28))
})

test_that("4.54: a ground support form has six squadrons, three with 24 lines and three with 18", {
  id <- log_sheet_fields[log_sheet_fields$form == "sgsu" & log_sheet_fields$field %in% "ID", ]
  expect_equal(id$rows, c(24, 24, 24, 18, 18, 18))
})

test_that("4.5: only unit boxes and blank cells have no printed label", {
  blank <- log_sheet_fields[is.na(log_sheet_fields$field), ]
  expect_setequal(blank$kind, c("unit_boxes", "blank_cells"))
})

test_that("4.51: every printed field has its place in the game", {
  game <- game_new(example_map(), strict = FALSE, logistics = TRUE)
  tables <- purrr::keep(unclass(game), is.data.frame)
  columns <- unlist(purrr::imap(tables, \(table, name) paste0(name, "$", names(table))), use.names = FALSE)
  places <- unique(unlist(strsplit(log_sheet_fields$held_in[!is.na(log_sheet_fields$held_in)], ", ")))
  functions <- paste0(getNamespaceExports("sandfront"), "()")
  expect_equal(setdiff(places, c(columns, functions)), character())
  without <- log_sheet_fields[is.na(log_sheet_fields$held_in), ]
  expect_true(all(without$form == "supply_requisition" | without$kind == "blank_cells" | without$field %in% "Supply Dump Nr."))
})
