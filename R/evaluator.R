# Resolution of `evaluator` arguments for tfd objects (#323) -----------------
#
# A tfd stores its evaluator as a function (`attr(x, "evaluator")`) plus a
# short label for printing (`attr(x, "evaluator_name")`). The function is
# resolved ONCE, where the user wrote the argument, by the tf function the
# user called (a `tfd()` method, `tf_evaluator<-`, or an entry point that
# forwards `...` to `tfd()`). Afterwards, the resolved (function, label) pair
# travels as a `tf_resolved_evaluator` object through inner dispatch and
# internal re-construction, so evaluators defined in a local scope keep
# working.
#
# Lookup rules for a bare name or a string: what ordinary evaluation finds in
# the caller's environment is used if it is a function; otherwise (not found,
# or not a function, e.g. a data column) a *function* of that name is looked
# up from there upwards (like `get(mode = "function")`), then in tf's
# namespace (so built-ins work with tf loaded but not attached).
#
# Labels: a function identical to a built-in gets the built-in's name;
# otherwise a string, bare name or `pkg::fn` gives that text; anything else
# is "<anonymous>".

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

# find a function called `name`: what evaluation finds from `env`, if it is a
# function; else the first function of that name from `env` upwards; else in
# tf's namespace. Returns NULL if there is none.
find_evaluator_function <- function(name, env) {
  found <- get0(name, envir = env)
  if (is.function(found)) {
    return(found)
  }
  get0(name, envir = env, mode = "function") %||%
    get0(name, envir = tf_namespace(), mode = "function")
}

check_evaluator_signature <- function(fun, arg, call) {
  formals_ok <- setequal(
    names(formals(args(fun)) %||% list()),
    c("x", "arg", "evaluations")
  )
  if (!formals_ok) {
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
    fun <- find_evaluator_function(value, env)
    if (is.null(fun)) {
      # (as before #323: a string naming a variable that holds the name)
      alias <- get0(value, envir = env)
      if (is_string(alias) && !identical(alias, value)) {
        return(as_resolved_evaluator(alias, alias, env, arg, call))
      }
      cli::cli_abort(
        "Can't find evaluator function {.val {value}}.",
        call = call
      )
    }
    label <- builtin_evaluator_name(fun)
    if (is.null(label)) {
      check_evaluator_signature(fun, arg, call)
    }
    return(new_resolved_evaluator(fun, label %||% value))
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
  label <- builtin_evaluator_name(value)
  if (is.null(label)) {
    check_evaluator_signature(value, arg, call)
    label <- if (is_symbol(expr)) {
      as_string(expr)
    } else if (is_call(expr, c("::", ":::"))) {
      paste(deparse(expr), collapse = "")
    } else {
      "<anonymous>"
    }
    if (label %in% builtin_evaluator_names()) {
      # a local function masking a built-in: don't let stored_evaluator()
      # swap it for the built-in later
      label <- paste(label, "(local)")
    }
  }
  new_resolved_evaluator(value, label)
}

# resolve a captured `evaluator` argument:
# * `quo`: from `enquo()` (or `enquos()`), for the expression and its env,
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
    # already resolved, e.g. passed on by do.call() in inner dispatch
    return(expr)
  }
  if (identical(qenv, emptyenv())) {
    qenv <- env
  }
  if (is_symbol(expr)) {
    # a bare name: like ordinary evaluation, but if that does not give a
    # function (or a resolved pair / NULL), look for a function of that name
    # (as `get(mode = "function")`), then use a string value as a name
    name <- as_string(expr)
    not_found <- new.env(parent = emptyenv())
    found <- get0(name, envir = qenv, ifnotfound = not_found)
    if (is.function(found) || is_resolved_evaluator(found) || is.null(found)) {
      return(as_resolved_evaluator(found, expr, qenv, arg, call))
    }
    fun <- find_evaluator_function(name, qenv)
    if (!is.null(fun)) {
      return(as_resolved_evaluator(fun, expr, qenv, arg, call))
    }
    if (is_string(found)) {
      return(as_resolved_evaluator(found, expr, qenv, arg, call))
    }
    cli::cli_abort(
      "Can't find evaluator function {.val {name}}.",
      call = call
    )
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

# evaluate `...` once and resolve an `evaluator` among them where the user
# wrote it. For tf functions that forward `...` to `tfd()`. Returns a named
# list of the values of `...` (with `evaluator` as a resolved pair, also if
# it was NULL) -- `"evaluator" %in% names(.)` tells whether it was supplied.
resolve_dots_evaluator <- function(..., .env, .call = caller_env()) {
  n <- ...length()
  nms <- ...names() %||% rep("", n)
  nms[is.na(nms)] <- ""
  i <- match("evaluator", nms)
  vals <- vector("list", n)
  for (j in seq_len(n)) {
    if (is.na(i) || j != i) vals[j] <- list(...elt(j))
  }
  if (!is.na(i)) {
    quos <- enquos(...)
    vals[i] <- list(resolve_evaluator(
      quos[[i]],
      value = function() ...elt(i),
      env = .env,
      call = .call
    ))
    # mark the promise as used (for `check_dots_used()`): for names and
    # literals, the resolver does not force it; a call is already forced
    try(...elt(i), silent = TRUE)
  }
  names(vals) <- nms
  vals
}
