#' @keywords internal
#' @importFrom dplyr last across all_of any_of arrange anti_join bind_cols bind_rows case_when
#'   coalesce count cur_group_id desc distinct filter first full_join group_by if_else
#'   inner_join lag lead left_join mutate n pull rename row_number rowwise select semi_join
#'   slice slice_head slice_max slice_min summarise transmute ungroup between near pick everything
#' @importFrom purrr accumulate compact detect imap iwalk keep list_rbind map map2 map2_lgl map2_chr map2_dbl map2_int
#'   detect_index map_chr map_dbl map_int map_lgl pmap pmap_chr pmap_dbl reduce
#' @importFrom rlang .data .env %||% abort set_names arg_match hash
#' @importFrom stringr fixed str_detect str_extract str_remove str_remove_all str_match str_replace str_replace_all str_split str_split_1 str_squish str_starts str_sub str_to_lower
#'   str_trim str_extract_all
#' @importFrom tibble as_tibble tibble tribble
#' @importFrom tidyr expand_grid pivot_longer pivot_wider unnest
#' @importFrom stats runif
#' @importFrom utils head tail
"_PACKAGE"

utils::globalVariables(c("map_hexes", "map_routes", "map_sides"))
