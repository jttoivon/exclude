# TODO
# * DONE Add option whether to emit messages or not
# * DONE Change parameter name fmt to something more sensible
# * DONE Add examples to functions
# * DONE Can exclude be made to work for vectors in addition to dataframe?
# * DONE Use some data from base instead of ggplot2::mpg
# * Maybe add an option that disables exclude completely
# * The examples still modify the name of the current exclude object. Fix this. 
# * DONE Maybe define store_state() and restore_state() functions. Added get_exclude() and set_exclude()
# * DONE Why get_exclude() function has different default value for parameter e_name
#    than functions init_exclude() and exclude()? That was on purpose,
#    but should exclude() function change the .current_e_name if e_name is not null?
#    Added a set_default option.
# * DONE Use package's namespace instead of global namespace for storing objects.
# * Is the reference/value semantics chosen correctly?


#' A constructor for the exclude class.
#'
#' @param data A dataframe on which exclusions will be performed.
#' @param statistics A named list of statistic functions.
#'
#' @return An S3 object of class exclude
#' @noRd
#'
#' @examples
#' new_exclude(mtcars, function(data) { list(count = nrow(data)) })
new_exclude <- function(data, statistics) {
  # Create an S3 object
  structure(list(old_stats=statistics(data), df=NULL, log=c(), statistics=statistics), 
            class = "exclude")
}

#' The update method for class exclude
#'
#' @description
#' An internal method. 
#' 
#' @param object An object of class exclude.
#' @param data A dataframe on which exclusions will be performed.
#' @param what Exclusion message.
#'
#' @return An S3 object of class exclude
#' 
#' @importFrom stats update
#' @export
#' @noRd
#' 
#' @examples
#' e <- new_exclude(mtcars, function(data) { list(count = nrow(data)) })
#' update(e, mtcars, "Exclusion") 
update.exclude <- function(object, data, what, ...) {
  #cat("here\n")
  stats <- object$statistics(data)    # Compute the statistics
  
  pretty <- function(x) format(x, big.mark=",", trim=TRUE)
  
  # Statistics of remaining data in string form
  remain <- purrr::imap_chr(stats, function(value, key) glue::glue("{key}={pretty(value)}")) %>% 
    paste(collapse=" ")
  # Difference of statistics in string form
  diff <- purrr::map_chr(names(stats), 
                         function(key) glue::glue("{key}={pretty(object$old_stats[[key]]-stats[[key]])}")) %>% 
    paste(collapse=" ")
  msg <- glue::glue("{what}: excluded {diff}, remaining {remain}")
  
  if (is.null(object$df)) {   # If the tibble is not yet created, create a one-row tibble
    object$df <- tibble::as_tibble_row(stats) %>% dplyr::mutate(name=what, .before=1)
  } else {
    object$df <- object$df %>% tibble::add_row(tibble::as_tibble_row(stats) %>% dplyr::mutate(name=what))
  }

  object$log <- append(object$log, msg)
  object$old_stats <- stats
  #str(object)
  #if (getOption("exclude.print_messages")) message(msg)
  object
}

#' Initialize an exclude object
#'
#' @param data A dataframe on which exclusions will be performed.
#' @param e_name Name of the exclude object.
#' @param statistics A named list of statistic functions.
#' @param what Name for the initial dataset.
#' @param set_default A boolean. Whether to set the current name to e_name.
#'
#' @return Returns the dataframe invisibly.
#' @seealso [exclude()] to log exclusions
#' @importFrom magrittr %>%
#' @export
#'
#' @examples
#' library(magrittr)
#' old <- exclude:::pop("default") # Only needed in the help page. Keeps environment clean.
#' init_exclude(mtcars)
#' invisible(exclude:::push(old, "default"))  # Only needed in the help page. Restore environment.
init_exclude <- function(data, 
                         e_name = "default",
                         statistics = function(data) { list(count = nrow(data)) },
                         what = "Original data",
                         set_default = TRUE) {
  #force(statistics)
  #.GlobalEnv[[".Exclude"]][[".current_e_name"]] <- e_name  # Set the name of the current exclude object
  if (set_default) set_current_name(e_name)
  
  e <- new_exclude(data, statistics)
  #str(e)
  e <- update(e, data, what)                               # Initial measurement of the statistics
  #str(e)
  
  #.GlobalEnv[[".Exclude"]][[e_name]] <- e                  # Store the exclude object
  set_object(e, e_name)
  
  invisible(data)
}

#' Record the exclusions performed on the dataframe.
#'
#' @param data Dataframe
#' @param what Exclusion message.
#' @param e_name Name of the exclude object. By default the name of the current exclusion object is used.
#' @param set_default A boolean. Whether to set the current name to e_name.
#'
#' @return Returns the dataframe invisibly.
#' @seealso [init_exclude()] to start tracking exclusions
#' @export
#'
#' @examples
#' library(magrittr)
#' old <- exclude:::pop("default") # Only needed in the help page. Keeps environment clean.
#' mtcars %>% 
#'   init_exclude() %>%
#'   dplyr::filter(gear != 3) %>%
#'   exclude()
#' invisible(exclude:::push(old, "default"))  # Only needed in the help page. Restore environment.
exclude <- function(data,
                    what="Exclusion",
                    e_name=NULL,
                    set_default = FALSE) {
  force(data)   # This is needed to prevent lazy evaluation, which breaks the side-effect
              # of setting a global variable.
  if (is.null(e_name)) {
    e_name <- get_current_name()
  } else {
    if (set_default) set_current_name(e_name)
  }
  
  e <- get_object(e_name)
  
  e <- update(e, data, what)    # Compute and store an exclusion into the object
  
  #.GlobalEnv[[".Exclude"]][[e_name]] <- e
  set_object(e, e_name)
  
  msg <- e$log[length(e$log)]
  if (getOption("exclude.print_messages")) message(msg)
  
  data
}

#' Get the exclude object with name e_name
#'
#' @param e_name Name of the wanted exclude object. Default value is the name of the current exclude object.
#'
#' @return An exclude object.
#' @export
#'
#' @examples
#' library(magrittr)
#' old <- exclude:::pop("default") # Only needed in the help page. Keeps environment clean.
#' mtcars %>% 
#'   init_exclude() %>%
#'   dplyr::filter(gear != 3) %>%
#'   exclude()
#' get_exclude()
#' invisible(exclude:::push(old, "default"))  # Only needed in the help page. Restore environment.
get_exclude <- function(e_name=NULL) {
  if (is.null(e_name))
    e_name <- get_current_name()
  get_object(e_name)
}

#' Store an exclude object by the given name
#'
#' @param e An exclude object
#' @param e_name A string. Object will be stored under this name
#' @param current A boolean value. Set also the current name.
#'
#' @returns NULL
#' @export
#'
#' @examples
#' library(magrittr)
#' old <- exclude:::pop("default") # Only needed in the help page. Keeps environment clean.
#' mtcars %>% 
#'   init_exclude() %>%
#'   dplyr::filter(gear != 3) %>%
#'   exclude()
#' e <- get_exclude()
#' set_exclude(e, e_name = "another")
#' invisible(exclude:::push(old, "default"))  # Only needed in the help page. Restore environment.
set_exclude <- function(e, e_name, current = FALSE) {
  set_object(e, e_name)
  if (current) set_current_name(e_name)
  invisible(NULL)
}

#' Print the exclude object
#'
#' @param x Object of class exclude.
#' @param ... Just to satisfy the requirement of the generic function.
#'
#' @return None
#' @export
#'
#' @examples
#' library(magrittr)
#' old <- exclude:::pop("default") # Only needed in the help page. Keeps environment clean.
#' mtcars %>% 
#'   init_exclude() %>%
#'   dplyr::filter(gear != 3) %>%
#'   exclude()
#' e <- get_exclude()
#' print(e)
#' invisible(exclude:::push(old, "default"))  # Only needed in the help page. Restore environment.
print.exclude <- function(x, ...) {
  cat(x$log, sep="\n")
}

# Write the exclusion messages to a file.
dump_exclude <- function(filename, e_name=NULL) {
  if (is.null(e_name))
    e_name <- get_current_name()
  writeLines(get_object(e_name)$.log, filename)
}

#' Convert an exclude object to tibble
#'
#' @param x An object of class exclude
#' @param ... Dummy
#'
#' @return A Tibble.
#' @export
#' @importFrom tibble as_tibble
#'
#' @examples
#' library(magrittr)
#' old <- exclude:::pop("default") # Only needed in the help page. Keeps environment clean.
#' mtcars %>% 
#'   init_exclude() %>%
#'   dplyr::filter(gear != 3) %>%
#'   exclude()
#' e <- get_exclude()
#' tibble::as_tibble(e)
#' invisible(exclude:::push(old, "default"))  # Only needed in the help page. Restore environment.
as_tibble.exclude <- function(x, ...) {
  # For some reason I need to use dplyr::lag instead of stats::lag
  x$df %>%
    dplyr::mutate(dplyr::across(-"name", function (c) {dplyr::lag(c) - c}, .names="diff_{.col}"))
}

#' Convert an exclude object to a data frame
#'
#' @param x An object of class exclude
#' @param ... Dummy. Only needed to satisfy the requirement from the generic as.data.frame function.
#'
#' @return A data.frame.
#' @export
#' @importFrom tibble as_tibble
#'
#' @examples
#' library(magrittr)
#' old <- exclude:::pop("default") # Only needed in the help page. Keeps environment clean.
#' mtcars %>% 
#'   init_exclude() %>%
#'   dplyr::filter(gear != 3) %>%
#'   exclude()
#' e <- get_exclude()
#' as.data.frame(e)
#' invisible(exclude:::push(old, "default"))  # Only needed in the help page. Restore environment.
as.data.frame.exclude <- function(x, ...) {
  base::as.data.frame(tibble::as_tibble(x))
}



#' Visualize the exclusion flow as a string in the dot language
#'
#' @description
#' The dot string can then be saved to a file with `cat(plot_flow(as_tibble(e)), file="example.dot")`
#' call, and the converted to png format using the following command:
#' `dot example.dot -T png -o example.png`
#'
#' @param df A data frame in form returned by as_tibble or as.data.frame
#'
#' @return A character vector describing are graph in the dot language
#' @export
#'
#' @examples
#' library(magrittr)
#' library(tibble)
#' old <- exclude:::pop("default") # Only needed in the help page. Keeps environment clean.
#' mtcars %>% 
#'   init_exclude() %>%
#'   dplyr::filter(gear != 3) %>%
#'   exclude()
#' e <- get_exclude()
#' plot_flow(as_tibble(e))
#' invisible(exclude:::push(old, "default"))  # Only needed in the help page. Restore environment.
plot_flow <- function(df) {
  orig <- df %>% purrr::pluck("name", 1)   # Save the name of the original dataset
  remain_cols <- df %>% dplyr::select(!("name" | tidyselect::starts_with("diff_"))) %>% colnames()
  diff_cols <- df %>% dplyr::select(tidyselect::starts_with("diff_")) %>% colnames()

  pretty <- function(x) format(x, big.mark=",", trim=TRUE)

  df <- df %>% dplyr::mutate(dplyr::across(tidyselect::all_of(diff_cols) | "name", dplyr::lead)) # Use thousand separators when printing a number

  # Remain nodes
  df <- df %>%
    dplyr::mutate(dplyr::across(tidyselect::all_of(remain_cols), function(x) sprintf("%s=%s", dplyr::cur_column(), pretty(x)))) %>%
    tidyr::unite("remain", tidyselect::all_of(remain_cols), sep="\\l")
  # Diff nodes
  df <- df %>%
    dplyr::mutate(dplyr::across(tidyselect::all_of(diff_cols), function(x) sprintf("%s=%s", stringr::str_remove(dplyr::cur_column(), "^diff_"), pretty(x)))) %>%
    tidyr::unite(diff, tidyselect::all_of(diff_cols), sep="\\l")

  #print(df)

  # Remain nodes
  df[[1, 'remain']] <- paste(orig, df[[1, 'remain']], sep="\\l")
  remain_nodes <- purrr::map_chr(1:nrow(df), function(i) glue::glue("P{i} [label = \"{df[[i, 'remain']]}\"]")) %>% paste(collapse="\n")

  # Diff nodes
  diff_nodes <- purrr::map_chr(1:(nrow(df)-1), function(i) glue::glue("M{i} [label = \"{df[[i, 'diff']]}\"]")) %>% paste(collapse="\n")

  # Vertical arrows
  vertical_arrows <- purrr::map_chr(1:(nrow(df)-1), function(i) glue::glue("P{i} -> P{i+1}")) %>% paste(collapse="\n")

  # Horizontal arrows
  horizontal_arrows <- purrr::map_chr(1:(nrow(df)-1), function(i) glue::glue("P{i} -> M{i}[label=\"{df[[i, 'name']]}\"]")) %>% paste(collapse="\n")

  # Force the layout of graph. The remain node and the corresponding diff node should be at the same height.
  layout <- purrr::map_chr(1:(nrow(df)-1), function(i) glue::glue("{{ rank=same; P{i}; M{i}}}")) %>% paste(collapse="\n")

  flow <- glue::glue('digraph graphname {{
  node [shape="box"];
  labeljust = l
               {remain_nodes}
               {diff_nodes}
               {vertical_arrows}
               {horizontal_arrows}
               {layout}
  }}')
  flow
}

#' Plot the exclusion diagram
#'
#' @param x An exclude object
#' @param ... Just to satisfy the requirement of the generic function.
#'
#' @return An object of class htmlwidget
#' @export
#'
#' @examples
#' library(magrittr)
#' old <- exclude:::pop("default") # Only needed in the help page. Keeps environment clean.
#' mtcars %>% 
#' init_exclude() %>%
#'   dplyr::filter(gear != 3) %>%
#'   exclude()
#' e <- get_exclude()
#' plot(e)
#' invisible(exclude:::push(old, "default"))  # Only needed in the help page. Restore environment.
plot.exclude <- function(x, ...) {
  tibble::as_tibble(x) %>% plot_flow() %>% DiagrammeR::grViz()
}

#' Plot the exclusion diagram
#'
#' @param df A dataframe of exclusions.
#' @param filename A string that tells where the plot will be saved. If the filename is not given
#' the plot will only be shown. Based on the filename extension, correct format is used.
#' Supported extensions are: .dot, .svg, .png.
#'
#' @returns The plot or the filename it was stored to.
#' @export
#' @importFrom tibble as_tibble
#'
#' @examples
#' library(magrittr)
#' old <- exclude:::pop("default") # Only needed in the help page. Keeps environment clean.
#' mtcars %>% 
#' init_exclude() %>%
#'   dplyr::filter(gear != 3) %>%
#'   exclude()
#' e <- get_exclude()
#' plot_exclusions(tibble::as_tibble(e))
#' invisible(exclude:::push(old, "default"))  # Only needed in the help page. Restore environment.
plot_exclusions <- function(df, filename = NULL) {
  if (is.null(filename)) {
    return(df %>% plot_flow() %>% DiagrammeR::grViz())
  } else if (stringr::str_ends(filename, ".svg")) {
    df %>% plot_flow() %>% DiagrammeR::grViz() %>% DiagrammeRsvg::export_svg() %>%
      cat(file = filename)
  } else if (stringr::str_ends(filename, ".dot")) {
    df %>% plot_flow() %>% cat(file = filename)
  } else if (stringr::str_ends(filename, ".png")) {
    tmp_filename <- tempfile()
    df %>% plot_flow() %>% cat(file = tmp_filename)
    cmd <- sprintf("dot %s -T png -o %s", tmp_filename, filename)
    system(cmd)
    unlink(tmp_filename)
  } else {
    stop("Unknown file extension")
  }
  return(filename)
}

# These internal functions are mainly used as helpers in testing

ls <- function() {
  setdiff(names(.GlobalEnv[[".Exclude"]]), ".current_e_name")
}

get_current_name <- function() {
  exclude_pkg_env[[".Exclude"]]$.current_e_name
}

set_current_name <- function(e_name) {
  exclude_pkg_env[[".Exclude"]][[".current_e_name"]] <- e_name
}

get_object <- function(e_name) {
  exclude_pkg_env[[".Exclude"]][[e_name]]
}

set_object <- function(object, e_name) {
  exclude_pkg_env[[".Exclude"]][[e_name]] <- object
}

pop <- function(e_name=NULL) {
  if (is.null(e_name))
    e_name <- get_current_name()
  e <- get_object(e_name)
  #rm(ename, envir=.GlobalEnv[[".Exclude"]])
  
  #.GlobalEnv[[".Exclude"]][[e_name]] <- NULL
  set_object(NULL, e_name)
  e
}

push <- function(e, e_name=NULL) {
  if (is.null(e_name))
    e_name <- get_current_name()
  old <- get_object(e_name)
  
  #.GlobalEnv[[".Exclude"]][[e_name]] <- e
  set_object(e, e_name)
  
  old
}

