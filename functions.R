read_shcs <- function(path) {
  haven::read_dta(here::here("data", "2601stata", path))
}



