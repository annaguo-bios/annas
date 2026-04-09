#' Load or install package
#'
#' This function allows you to load a package if it is already installed, or install it first if it is not.
#' @param pkg A character string specifying the name of the package to be loaded or installed.
#' @keywords package
#' @export
#' @examples
#' usepkg("ggplot2") # Example of loading or installing the ggplot2 package
#' @importFrom utils install.packages
#'
usepkg <- function(pkg) {
  if (!require(pkg, character.only = TRUE)) { # check if the package is installed
    install.packages(pkg, dependencies = TRUE) # install the package if not installed
    library(pkg, character.only = TRUE) # load the package
  }
}



#' Release call arguments into the environment
#'
#' This function takes a function call expression and evaluates its arguments, assigning them to the current environment. It is useful for debugging or when you want to access the arguments of a function call directly.
#' @param call_expr A function call expression whose arguments you want to release into the environment.
#' @param envir The environment in which to assign the evaluated arguments. Defaults to the parent frame.
#' @keywords environment
#' @export
#' @examples
#' release arg1 = 10; arg2 = "hello"
#' \dontrun{
#' release_call_args(quote(my_function(arg1 = 10, arg2 = "hello")))
#' }
release_call_args <- function(call_expr, envir = parent.frame()) {
  call_expr <- substitute(call_expr)

  if (!is.call(call_expr)) {
    stop("Input must be a function call.")
  }

  arg_names <- names(call_expr)[-1]
  arg_exprs <- as.list(call_expr)[-1]

  for (i in seq_along(arg_exprs)) {
    nm <- arg_names[i]
    if (is.null(nm) || !nzchar(nm)) {
      warning("Skipping unnamed argument at position ", i)
      next
    }
    assign(nm, eval(arg_exprs[[i]], envir = envir), envir = envir)
    message("Released: ", nm)
  }

  invisible(NULL)
}
