#' Trace Function Calls
#'
#' @description
#' An R6 class that wraps a function so that every call made through the
#' wrapper is recorded — the arguments supplied and the result returned —
#' for later inspection. Useful for understanding or visualizing how a
#' function (such a function to be optimized or integrated) is called
#' internally by another function.
#'
#' @details
#' Create an \code{R6Trace} object around the function you want to trace
#' with \code{R6Trace$new(FUN)}. Rather than calling \code{FUN} directly,
#' pass \code{$run()} (which returns a tracing wrapper function) to
#' whatever calls the function, e.g. \code{integrate(tnorm$run(), ...)} or
#' \code{optim(par, tfr$run())}. Each call made through the wrapper
#' evaluates \code{FUN} and records its arguments and result in
#' \code{args_res}, an \code{R6DLL}.
#'
#' Use \code{$extract_result()} and \code{$extract_arg()} to retrieve the
#' recorded results and arguments after the calls have been made, and
#' \code{$reset()} to clear the recorded calls (optionally replacing
#' \code{FUN}) before tracing again.
#'
#' @examples
#' 
#' # simple example with sum to show exact arguments
#' tsum <- R6Trace$new(sum)
#' tsum$run()(1:2, 3)
#' tsum$run()(4, 5:6)
#' tsum$ncalls
#'
#' tsum$args_res$toList(simplify=FALSE)
#'
#' tsum$extract_result()
#'
#' tsum$extract_arg(1)
#' tsum$extract_arg(2)
#' tsum$extract_arg(function(x) c(x[[1]], x[[2]]))
#' tsum$extract_arg(function(x) c(x[[1]], x[[2]]), simplify=FALSE)
#'
#' # integrate and dnorm
#'
#' tnorm <- R6Trace$new(dnorm)
#' integrate(tnorm$run(), lower = -2, upper = Inf)
#'
#' tnorm$ncalls
#' tnorm$extract_result()
#' tnorm$extract_arg()
#'
#' tnorm$reset()
#' integrate(tnorm$run(), lower=0, upper=10, mean=1, sd=0.5)
#' tnorm$ncalls
#' (tmp1 <- tnorm$extract_result() )
#' (tmp2 <- tnorm$extract_arg(1) )
#' tnorm$extract_arg(2)
#' tnorm$extract_arg(3)
#' tnorm$extract_arg('mean')
#'
#' curve(dnorm(x, 1, 0.5), from= -1, to = 11)
#' abline(v=c(0,10))
#' abline(v=tmp2[,1], col='red')
#' abline(v=tmp2[,2], col='forestgreen')
#' abline(v=tmp2[,3], col='blue')
#' abline(v=tmp2[,4], col='orange')
#' abline(v=tmp2[,5], col='purple')
#'
#' # optim and banana function (copied from the optim help page)
#'
#' tfr <- R6Trace$new(
#'   fr <- function(x) {   ## Rosenbrock Banana function
#'     x1 <- x[1]
#'     x2 <- x[2]
#'     100 * (x2 - x1 * x1)^2 + (1 - x1)^2
#'   }
#' )
#'
#' opt1 <- optim(c(-1.2, 1), tfr$run())
#' opt1
#'
#' tmp.x <- seq(-1.4, 1.2, length.out=100)
#' contour(tmp.x, tmp.x,
#'   outer(tmp.x, tmp.x, FUN=function(x1, x2) 100 * (x2 - x1 * x1)^2 + (1 - x1)^2),
#'   levels=c(1, 5, 15, 25, 50, 75, 100, 125)
#' )
#'
#' x.vals <- t(tfr$extract_arg())
#' lines(x.vals, col='blue')
#'
#' tfr$reset()
#' opt2 <- optim(c(0, 1), tfr$run())
#' opt2
#'
#' x.vals <- t(tfr$extract_arg())
#' lines(x.vals, col='red')
#'
#' @export
R6Trace <- R6Class("R6Trace",
  public = list(

    #' @field args_res An \code{R6DLL} storing, for each traced call, a
    #'   list with elements \code{args} (the list of arguments supplied)
    #'   and \code{result} (the value \code{FUN} returned).
    args_res = NULL,

    #' @field FUN function. The function being traced.
    FUN = NULL,

    #' @description
    #' Create a new \code{R6Trace} object wrapping \code{FUN}.
    #' @param FUN Function to trace. Required.
    initialize = function(FUN) {
      if(missing(FUN)) stop("A Function must be supplied")
      self$FUN <- FUN
      self$args_res <- R6DLL$new()
    },

    #' @description
    #' Clear all recorded calls, optionally replacing the traced function.
    #' @param FUN Function. If supplied, replaces \code{FUN} as the
    #'   function to trace; otherwise the current \code{FUN} is kept.
    reset = function(FUN) {
      if(!missing(FUN)) {
        self$FUN <- FUN
      }
      self$args_res <- R6DLL$new()
    },

    #' @description
    #' Return a wrapper function around \code{FUN} that records its
    #' arguments and result each time it is called. Pass the returned
    #' function to whatever should call \code{FUN} (e.g. \code{optim()}
    #' or \code{integrate()}).
    #' @return A function of \code{...} that calls \code{FUN(...)},
    #'   records the call in \code{args_res}, and returns \code{FUN}'s
    #'   result.
    run = function() {
      function(...) {
        dots <- list(...)
        res <- self$FUN(...)
        self$args_res$push(list(args=dots, result=res))
        return(res)
      }
    },

    #' @description
    #' Extract the recorded result of each traced call.
    #' @param simplify Logical. Passed to \code{R6DLL$toList} to control
    #'   whether the result is simplified (e.g. to a vector or matrix).
    #'   Default \code{TRUE}.
    #' @return A list (or simplified vector/matrix, per
    #'   \code{R6DLL$toList}) of the results returned by \code{FUN} on
    #'   each traced call, in call order.
    extract_result = function(simplify=TRUE) {
      self$args_res$toList(function(x) x[["result"]], simplify=simplify)
    },

    #' @description
    #' Extract a particular argument (or a function of the arguments)
    #' from each traced call.
    #' @param arg Which argument to extract from each call's argument
    #'   list, or a function to apply to that list. If a function, it
    #'   is applied to the full list of arguments supplied in each call
    #'   and its return value is used. If a name, position (numeric), or
    #'   other value, it is used as \code{x[[arg]]} on each call's
    #'   argument list. If none of these (e.g. a bare symbol), it is
    #'   deparsed to a character string and used as the list index.
    #'   Default \code{1} (the first argument).
    #' @param simplify Logical. Passed to \code{R6DLL$toList} to control
    #'   whether the result is simplified (e.g. to a vector or matrix).
    #'   Default \code{TRUE}.
    #' @return A list (or simplified vector/matrix, per
    #'   \code{R6DLL$toList}) of the extracted argument values, one per
    #'   traced call, in call order.
    extract_arg = function(arg=1, simplify=TRUE) {
      if(!is.function(arg) && !is.character(arg) && !is.numeric(arg) &&
         !is.logical(arg)) {
        arg <- deparse(substitute(arg))
      }
      if(is.function(arg)) {
        efun <- arg
      } else {
        efun <- function(x) {
          x[[arg]]
        }
      }
      self$args_res$toList(function(x) efun(x[["args"]]), simplify=simplify)
    }
  ),
  active = list(

    #' @field ncalls Integer. The number of calls recorded so far (i.e.
    #'   \code{args_res$length}).
    ncalls = function() {
      self$args_res$length
    }
  )
)


