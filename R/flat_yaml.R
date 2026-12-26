#' Read a settings file whose groups are only headings
#'
#' Reads a YAML file into one flat list. A key may stand at the top or one level down, in a group
#' whose name is there for the reader only, so moving a setting between groups changes nothing. A
#' key the program does not know, or one given twice, stops the read and is named.
#'
#' YAML 1.1 reads `y` and `n` as true and false, which would lose the `y` of a position. Here they
#' stay text, while `true`, `false`, `yes` and `no` still read as `TRUE` and `FALSE`.
#'
#' @param x The file's path.
#' @param known The keys allowed.
#' @param template The file that lists every setting, named when a key is not known.
#' @param who What reads the settings, for the message.
#' @return A named list, one element a key.
#' @export
#' @examples
#' file <- tempfile(fileext = ".yml")
#' writeLines(c("site:", "  area_km2: 60", "step_hours: 1"), file)
#' read_flat_yaml(file, known = c("area_km2", "step_hours"), template = "site.yml")
read_flat_yaml <- function(x, known, template, who = "the script") {
  # YAML 1.1 reads y and n as true and false, so the key y of a gauge's position would be
  # lost: they stay text, and true, false, yes and no stay TRUE and FALSE.
  keep <- function(word, flag) function(v) if (v %in% c(word, toupper(word))) v else flag
  raw <- yaml::read_yaml(x, handlers = list("bool#yes" = keep("y", TRUE),
                                            "bool#no" = keep("n", FALSE)))
  if (is.null(raw)) raw <- list()
  .check(is.list(raw) && (!length(raw) || !is.null(names(raw))),
         paste0("The settings file must hold keys and values, as in ", template))
  flat <- list()
  unknown <- character(0)
  repeated <- character(0)
  take <- function(key, value, where) {
    if (!key %in% known) {
      unknown <<- c(unknown, paste0(where, key))
    } else if (key %in% names(flat)) {
      repeated <<- c(repeated, key)
    } else {
      flat[key] <<- list(value)
    }
  }
  for (key in names(raw)) {
    value <- raw[[key]]
    if (key %in% known) {
      take(key, value, "")
    } else if (is.list(value) && !is.null(names(value)) && all(nzchar(names(value)))) {
      for (k in names(value)) take(k, value[[k]], paste0(key, ": "))
    } else {
      unknown <- c(unknown, key)
    }
  }
  .check(!length(unknown),
         paste0("Settings ", who, " does not know: ", paste(unknown, collapse = ", "),
                ". Check the spelling against ", template, "."))
  .check(!length(repeated),
         paste0("Settings given twice: ", paste(unique(repeated), collapse = ", "), "."))
  flat
}
