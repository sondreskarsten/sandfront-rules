#' Dice
#'
#' `roll_d6()` and `roll_2d6()` give one die and the sum of two. `roll_d66()`
#' reads two dice of different size, the larger-sized die as tens and the smaller
#' as units, so all 36 results from 11 to 66 are equally likely (3.1, 12.42).
#' `d66_sum()` adds the two dice of such a roll, as chart 15.79 needs (15.73).
#'
#' Every function of the package that needs a roll takes it as an argument whose
#' default rolls the dice, so a result can be fixed or replayed with [set.seed()].
#' While [reenact_game()] plays, the three functions hand each roll to its reader of
#' the dice, which notes it and may fix it to a face the dice can show; without a
#' reader they draw as before.
#'
#' @param n Number of rolls.
#' @param roll A sequential two-dice roll, 11 to 66.
#'
#' @returns A numeric vector.
#' @family dice and charts
#' @export
#' @examples
#' set.seed(1)
#' roll_d6(3)
#' roll_2d6(3)
#' roll_d66()
#' d66_sum(34)
roll_d6 <- function(n = 1) if (is.null(dice_box$read)) sample.int(6L, n, replace = TRUE) else dice_box$read("d6", n)

#' @rdname roll_d6
#' @export
roll_2d6 <- function(n = 1) if (is.null(dice_box$read)) roll_d6(n) + roll_d6(n) else dice_box$read("2d6", n)

#' @rdname roll_d6
#' @export
roll_d66 <- function(n = 1) if (is.null(dice_box$read)) 10L * roll_d6(n) + roll_d6(n) else dice_box$read("d66", n)

#' @rdname roll_d6
#' @export
d66_sum <- function(roll = roll_d66()) roll %/% 10 + roll %% 10

#' Round halves up
#'
#' `round_half_up()` rounds to the nearest whole number, with halves going up. It is
#' the rounding of actual combat points (11.32) and is used wherever the package
#' rounds a share in that way.
#'
#' @param x A numeric vector.
#'
#' @returns A numeric vector.
#' @family dice and charts
#' @export
#' @examples
#' round_half_up(c(10.8, 6.5, 6.4))
round_half_up <- function(x = 0.5) floor(x + 0.5 + 1e-9)

dice_box <- new.env(parent = emptyenv())

ceiling_safe <- function(x) ceiling(x - 1e-9)
floor_safe <- function(x) floor(x + 1e-9)
