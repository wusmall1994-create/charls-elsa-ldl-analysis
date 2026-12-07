read_elsa <- function(path, ...) {
  copy <- tempfile(fileext = ".dta")
  on.exit(unlink(copy))
  stopifnot(file.copy(path, copy))
  haven::read_dta(copy, ...)
}
