read_shcs <- function(path) {
  haven::read_dta(here::here("data", "2601stata", path))
}


count_pct <- function(.data, ..., name = "n") {
  .data |>
    dplyr::count(..., name = name) |>
    dplyr::mutate(pct = 100 * prop.table(.data[[name]]))
}



