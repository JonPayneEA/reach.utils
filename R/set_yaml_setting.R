#' Change one setting in a YAML file, leaving the rest as it is
#'
#' Replaces the first line that gives `key`, with any lines indented under it, and leaves every
#' other line and comment alone. The replaced line's own comment goes with it. A key the file does
#' not give is added at the end of its `group`, or of the file. If the change would leave the file
#' unreadable, the file is put back and the call stops.
#'
#' Only the text of the file is changed, so its comments and order survive, as they would not if
#' it were read and written again.
#'
#' @param file The settings file's path.
#' @param key The setting's name.
#' @param value A number, text, `TRUE` or `FALSE`; a vector of them; or a list of vectors, such as
#'   several pairs of dates, or of named lists, such as `list(list(name = "Alert", value = 12))`.
#'   `NULL` and `NA` write `null`.
#' @param group The heading a missing key is added under, such as `"data"`; `NULL` for the top
#'   level.
#' @return The file's path, invisibly.
#' @seealso [read_flat_yaml()]
#' @export
#' @examples
#' file <- tempfile(fileext = ".yml")
#' writeLines(c("data:", "  step_hours: 0.25   # 15 minutes", "effort: standard"), file)
#' set_yaml_setting(file, "step_hours", 1)
#' set_yaml_setting(file, "rain", "rain.csv", group = "data")
#' readLines(file)
set_yaml_setting <- function(file, key, value, group = NULL) {
  .check(is.character(file) && length(file) == 1 && file.exists(file),
         "file must be a settings file that exists")
  .check(is.character(key) && length(key) == 1 && nzchar(key), "key must be one setting's name")
  value <- .yml_value(value)
  lines <- readLines(file, warn = FALSE)
  at <- grep(paste0("^\\s*", key, ":(\\s|$)"), lines)[1]
  new <- if (is.na(at) && !is.null(group)) {
    # A setting that sits inside a group (data: rain) goes at the end of that group.
    g <- grep(paste0("^", group, ":"), lines)[1]
    .check(!is.na(g), paste0("There is no ", group, ": group in ", basename(file)))
    end <- g
    inside <- grepl("^\\s+\\S", lines) | !nzchar(lines) | grepl("^\\s*#", lines)
    while (end < length(lines) && inside[end + 1]) end <- end + 1
    while (end > g && !grepl("^\\s+\\S", lines[end])) end <- end - 1
    c(lines[seq_len(end)], paste0("  ", key, ": ", value), lines[-seq_len(end)])
  } else if (is.na(at)) {
    c(lines, if (length(lines) && nzchar(lines[length(lines)])) "", paste0(key, ": ", value))
  } else {
    indent <- sub("^(\\s*).*", "\\1", lines[at])
    deeper <- integer(0)
    i <- at + 1
    under <- grepl("^\\s+[^#[:space:]]", lines) &
      nchar(sub("^(\\s*).*", "\\1", lines)) > nchar(indent)
    while (i <= length(lines) && under[i]) {
      deeper <- c(deeper, i)
      i <- i + 1
    }
    changed <- replace(lines, at, paste0(indent, key, ": ", value))
    if (length(deeper)) changed[-deeper] else changed
  }
  writeLines(new, file)
  ok <- tryCatch({
    yaml::read_yaml(file)
    TRUE
  }, error = function(e) FALSE)
  if (!ok) {
    writeLines(lines, file)
    stop("Setting ", key, " would leave ", basename(file), " unreadable, so it is unchanged.",
         call. = FALSE)
  }
  invisible(file)
}

# One line of YAML for an R value: text quoted (a backslash, as in a Windows path, doubled, or
# YAML would read it as the start of a special character), logicals true or false,
# vectors as [a, b], NULL and NA as null.
.yml_value <- function(x) {
  refused <- paste("A setting set here must be a number, text, TRUE or FALSE, a vector of",
                   "them, or a list of vectors or of named lists of them")
  .check(is.null(x) || is.list(x) || is.atomic(x), refused)
  if (is.null(x) || (length(x) == 1 && is.na(x))) return("null")
  one <- function(v) {
    if (is.logical(v)) {
      tolower(as.character(v))
    } else if (is.numeric(v)) {
      format(v, digits = 15, trim = TRUE)
    } else {
      paste0("\"", gsub("([\\\\\"])", "\\\\\\1", as.character(v)), "\"")
    }
  }
  # A list of vectors, such as a window of blocks: list(c("2010-10-01", "2012-09-30"), ...)
  if (is.list(x)) {
    # A named list, such as list(name = "Alert", value = 12), is written {name: "Alert", value: 12}.
    entry <- function(v) {
      is.list(v) && length(v) > 0L && !is.null(names(v)) && all(nzchar(names(v))) &&
        all(vapply(v, function(e) is.null(e) || is.atomic(e), TRUE))
    }
    .check(all(vapply(x, function(v) is.atomic(v) || entry(v), TRUE)), refused)
    each <- vapply(x, function(v) {
      if (!is.list(v)) return(.yml_value(I(v)))
      paste0("{", paste0(names(v), ": ", vapply(v, .yml_value, ""), collapse = ", "), "}")
    }, "")
    return(paste0("[", paste(each, collapse = ", "), "]"))
  }
  if (length(x) == 1 && !inherits(x, "AsIs")) return(one(x))
  paste0("[", paste(vapply(x, one, ""), collapse = ", "), "]")
}
