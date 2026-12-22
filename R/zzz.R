# Create a package-specific environment
exclude_pkg_env <- new.env(parent = emptyenv())

# Initialize the package
.onLoad <- function(libname, pkgname) {
  # Create the exclude environment
#  if (is.null(.GlobalEnv[[".Exclude"]]))
#    .GlobalEnv[[".Exclude"]] <- list()   # This will contain all Exclude objects
  if (is.null(exclude_pkg_env[[".Exclude"]]))
    exclude_pkg_env[[".Exclude"]] <- list()   # This will contain all Exclude objects
  
  # Set default exclude object name
  #.GlobalEnv[[".Exclude"]]$.current_e_name <- "default"
  set_current_name("default")
  
  # Set the 'exclude.print_messages' option, if unset.
  op <- options()
  op.exclude <- list(
    exclude.print_messages = TRUE
  )
  toset <- !(names(op.exclude) %in% names(op))
  if (any(toset)) options(op.exclude[toset])
  
  invisible()
}