# Resolution of `evaluator` arguments for tfd objects (#323) -----------------
#
# A tfd stores its evaluator as a function (`attr(x, "evaluator")`) plus a
# short label for printing (`attr(x, "evaluator_name")`). The function is
# resolved ONCE, where the user wrote the argument, by the tf function the
# user called: a `tfd()` / `tfd_mv()` method, `tf_evaluator<-`, or a tf
# function with an explicit `evaluator` argument after `...` (e.g.
# `as.tfd()`, `tf_interpolate()`, `tf_warp()`, `tf_rebase()`). Afterwards,
# the resolved (function, label) pair travels as a `tf_resolved_evaluator`
# object through inner dispatch and internal re-construction, so evaluators
# defined in a local scope keep working.
#
# Lookup rules for a bare name or a string: what ordinary evaluation finds in
# the caller's environment is used if it is a function; otherwise (not found,
# or not a function, e.g. a data column or `NULL`) a *function* of that name
# is looked up from there upwards (like `get(mode = "function")`), then in
# tf's namespace (so built-ins work with tf loaded but not attached). As
# before #323, a string may name a variable holding the name of the function
# (one level of indirection). Each binding is read at most once.
#
# Labels: a function identical to a built-in gets the built-in's name;
# otherwise a string, bare name or `pkg::fn` gives that text (with " (local)"
# appended if that text is a built-in's name); anything else is
# "<anonymous>".

builtin_evaluator_names <- function() {
  c(
    "tf_approx_linear",
    "tf_approx_spline",
    "tf_approx_none",
    "tf_approx_fill_extend",
    "tf_approx_locf",
    "tf_approx_nocb"
  )
}

tf_namespace <- function() topenv(environment(tf_namespace))

new_resolved_evaluator <- function(fun, name) {
  structure(list(fun = fun, name = name), class = "tf_resolved_evaluator")
}

is_resolved_evaluator <- function(x) inherits(x, "tf_resolved_evaluator")

default_evaluator <- function() {
  new_resolved_evaluator(tf_approx_linear, "tf_approx_linear")
}

# name of the built-in evaluator identical to `fun`, NULL if none
builtin_evaluator_name <- function(fun) {
  ns <- tf_namespace()
  for (b in builtin_evaluator_names()) {
    if (identical(fun, get(b, envir = ns))) return(b)
  }
  NULL
}

# the stored (function, label) pair of a tfd, NULL for other objects.
# Objects read from disk carry their own (possibly outdated) copy of a
# built-in evaluator: for built-in labels, the current built-in is returned.
stored_evaluator <- function(x) {
  fun <- attr(x, "evaluator")
  if (!is_tfd(x) || !is.function(fun)) {
    return(NULL)
  }
  name <- attr(x, "evaluator_name")
  if (!is_string(name) || is.na(name)) {
    name <- builtin_evaluator_name(fun) %||% "<anonymous>"
  }
  if (name %in% builtin_evaluator_names()) {
    fun <- get(name, envir = tf_namespace())
  }
  new_resolved_evaluator(fun, name)
}

# set the stored evaluator of tfd `x` to the resolved pair `evaluator`
set_stored_evaluator <- function(x, evaluator) {
  attr(x, "evaluator") <- evaluator$fun
  attr(x, "evaluator_name") <- evaluator$name
  x
}

# the stored evaluator of the first tfd in the list `tfs` (the default if
# there is none), with a message if the other tfds use different evaluator
# functions (compared after built-in normalization, see stored_evaluator()).
pick_evaluator <- function(tfs) {
  ret <- NULL
  differ <- FALSE
  for (x in tfs) {
    e <- stored_evaluator(x)
    if (is.null(e)) {
      next
    }
    if (is.null(ret)) {
      ret <- e
    } else if (!identical(e$fun, ret$fun)) {
      differ <- TRUE
    }
  }
  if (is.null(ret)) {
    return(default_evaluator())
  }
  if (differ) {
    evaluator_name <- ret$name
    cli::cli_inform(c(
      "!" = "Inputs have different evaluators, result has {evaluator_name}."
    ))
  }
  ret
}

# look up `name` from `env` upwards, reading each binding at most once.
# Returns `found` (is there a binding?), `value` (what ordinary evaluation
# gives) and `fun` (the first function of that name from `env` upwards, else
# in tf's namespace, else NULL).
lookup_evaluator_name <- function(name, env) {
  found <- FALSE
  value <- NULL
  fun <- NULL
  while (!identical(env, emptyenv())) {
    if (exists(name, envir = env, inherits = FALSE)) {
      v <- get(name, envir = env, inherits = FALSE)
      if (!found) {
        found <- TRUE
        value <- v
      }
      if (is.function(v)) {
        fun <- v
        break
      }
    }
    env <- parent.env(env)
  }
  # (only tf's own namespace: its parents were visited by the walk already)
  fun <- fun %||%
    get0(name, envir = tf_namespace(), mode = "function", inherits = FALSE)
  list(found = found, value = value, fun = fun)
}

# label for the evaluator function `fun` given as `text` (a name, or NULL)
evaluator_label <- function(fun, text = NULL) {
  builtin <- builtin_evaluator_name(fun)
  if (!is.null(builtin)) {
    return(builtin)
  }
  if (is.null(text)) {
    return("<anonymous>")
  }
  if (text %in% builtin_evaluator_names()) {
    # a local function masking a built-in: don't let stored_evaluator() swap
    # it for the built-in later
    return(paste(text, "(local)"))
  }
  text
}

# the same check as before #323: exactly the arguments x, arg, evaluations
# (in any order), plus optionally `...`
check_evaluator_signature <- function(fun, arg, call) {
  ok <- checkmate::check_function(
    fun,
    args = c("x", "arg", "evaluations"),
    nargs = 3
  )
  if (!isTRUE(ok)) {
    cli::cli_abort(
      c(
        "{.arg {arg}} must be a function with arguments {.arg x}, {.arg arg} and {.arg evaluations}.",
        x = "It has arguments {.val {names(formals(args(fun)))}}."
      ),
      call = call
    )
  }
  invisible(fun)
}

new_checked_evaluator <- function(fun, text, arg, call) {
  label <- evaluator_label(fun, text)
  if (!label %in% builtin_evaluator_names()) {
    check_evaluator_signature(fun, arg, call)
  }
  new_resolved_evaluator(fun, label)
}

abort_evaluator_not_found <- function(name, call) {
  cli::cli_abort("Can't find evaluator function {.val {name}}.", call = call)
}

# resolve the name `name` (a string) from `env`: a function of that name, or
# (if `alias`) the function named by a string variable of that name
resolve_evaluator_name <- function(name, env, arg, call, alias = TRUE) {
  lk <- lookup_evaluator_name(name, env)
  if (!is.null(lk$fun)) {
    return(new_checked_evaluator(lk$fun, name, arg, call))
  }
  if (alias && is_string(lk$value)) {
    # (as before #323: a string naming a variable that holds the name)
    return(resolve_evaluator_name(lk$value, env, arg, call, alias = FALSE))
  }
  abort_evaluator_not_found(name, call)
}

# turn a value (function, string, resolved pair or NULL) into a resolved
# pair; `expr` is the expression that supplied it (for the label), `env`
# where to look up strings.
as_resolved_evaluator <- function(
  value,
  expr,
  env,
  arg = "evaluator",
  call = caller_env()
) {
  if (is.null(value) || is_resolved_evaluator(value)) {
    return(value)
  }
  if (is_string(value)) {
    return(resolve_evaluator_name(value, env, arg, call))
  }
  if (!is.function(value)) {
    cli::cli_abort(
      c(
        "{.arg {arg}} must be a function or the name of a function.",
        x = "Got {.obj_type_friendly {value}}."
      ),
      call = call
    )
  }
  text <- if (is_symbol(expr)) {
    as_string(expr)
  } else if (is_call(expr, c("::", ":::"))) {
    paste(deparse(expr), collapse = "")
  }
  new_checked_evaluator(value, text, arg, call)
}

# resolve a captured `evaluator` argument:
# * `quo`: from `enquo()`, for the expression and its env,
# * `value`: a function forcing the argument's promise (so it is evaluated
#   exactly once, with ordinary R semantics); if NULL, `quo` is evaluated,
# * `env`: fallback for literal strings, i.e. the frame that called the
#   user-facing tf function.
resolve_evaluator <- function(
  quo,
  value = NULL,
  env,
  arg = "evaluator",
  call = caller_env()
) {
  expr <- quo_get_expr(quo)
  qenv <- quo_get_env(quo)
  while (is_quosure(expr)) {
    qenv <- quo_get_env(expr)
    expr <- quo_get_expr(expr)
  }
  if (is_resolved_evaluator(expr)) {
    # already resolved, e.g. passed on by inject() or do.call()
    return(expr)
  }
  if (identical(qenv, emptyenv())) {
    qenv <- env
  }
  if (is_symbol(expr)) {
    # a bare name: like ordinary evaluation, but if that does not give a
    # function (or a resolved pair), look for a function of that name (as
    # `get(mode = "function")`); then a NULL value requests the default and a
    # string value is used as the name of the function
    name <- as_string(expr)
    lk <- lookup_evaluator_name(name, qenv)
    if (is_resolved_evaluator(lk$value)) {
      return(lk$value)
    }
    if (is.function(lk$value)) {
      return(new_checked_evaluator(lk$value, name, arg, call))
    }
    if (!is.null(lk$fun)) {
      return(new_checked_evaluator(lk$fun, name, arg, call))
    }
    if (lk$found && is.null(lk$value)) {
      return(NULL)
    }
    if (is_string(lk$value)) {
      return(resolve_evaluator_name(lk$value, qenv, arg, call, alias = FALSE))
    }
    abort_evaluator_not_found(name, call)
  }
  value <- if (!is_call(expr)) {
    # a value (literal string, NULL, or a function / resolved pair inlined
    # by `do.call()` or a forced promise)
    expr
  } else if (is.function(value)) {
    value()
  } else {
    eval_bare(expr, qenv)
  }
  as_resolved_evaluator(value, expr, qenv, arg, call)
}

# for tf functions with an `evaluator` argument after `...` (which therefore
# can't be abbreviated): abort for abbreviations in `...`, which reached
# `tfd()` before #323 and would now be ignored.
check_evaluator_not_abbreviated <- function(..., call = caller_env()) {
  nms <- ...names()
  if (is.null(nms)) {
    return(invisible())
  }
  abbrev <- nms[
    !is.na(nms) &
      nzchar(nms) &
      nms != "evaluator" &
      startsWith("evaluator", nms)
  ]
  if (length(abbrev)) {
    cli::cli_abort(
      c(
        "Argument {.arg {abbrev[1]}} can't be abbreviated here.",
        i = "Use {.code evaluator = } instead."
      ),
      call = call
    )
  }
  invisible()
}
