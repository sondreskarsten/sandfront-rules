located <- function(game, lanes, tons = 4000) {
  game$convoys <- dplyr::bind_rows(game$convoys, tibble::tibble(turn = game$clock$turn, lane = lanes, tons = tons, ammunition = 100, fuel = 100,
                                                                stores = 100, spotted = TRUE, lost_percent = 0, arrived = FALSE))
  game
}

aside <- function(game, ...) advance_to(game, "air planning") |> designate_strategic(c(...))
