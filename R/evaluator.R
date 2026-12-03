# Resolution of `evaluator` arguments for tfd objects (#323) -----------------
#
# A tfd stores its evaluator as a function (`attr(x, "evaluator")`) plus a
# short label for printing (`attr(x, "evaluator_name")`). The function is
# resolved ONCE, in the caller's environment, when the user-facing constructor
# (or `tf_evaluator<-`) is called. Afterwards, the resolved (function, label)
# pair travels as a `tf_resolved_evaluator` object through inner dispatch and
# internal re-construction, so nothing is ever looked up by name again and
# evaluators defined in a local scope keep working.

new_resolved_evaluator <- function(fun, name) {
  structure(list(fun = fun, name = name), class = "tf_resolved_evaluator")
}

is_resolved_evaluator <- function(x) inherits(x, "tf_resolved_evaluator")

default_evaluator <- function() {
  new_resolved_evaluator(tf_approx_linear, "tf_approx_linear")
}

# the stored (function, label) pair of a tfd, NULL for other objects
stored_evaluator <- function(x) {
  fun <- attr(x, "evaluator")
  if (!is_tfd(x) || !is.function(fun)) {
    return(NULL)
  }
  new_resolved_evaluator(fun, attr(x, "evaluator_name") %||% "<anonymous>")
}

# short label for an evaluator function, derived from the expression that
# supplied it: bare name -> name, `pkg::fn` -> "pkg::fn", anonymous function
# (or a function object inlined by do.call()) -> "<anonymous>" unless it is
# one of tf's built-in evaluators.
evaluator_label <- function(expr, fun) {
  while (is_quosure(expr)) {
    expr <- quo_get_expr(expr)
  }
  if (is_symbol(expr)) {
    return(as_string(expr))
  }
  if (is_call(expr, c("::", ":::"))) {
    return(paste(deparse(expr), collapse = ""))
  }
  if (is.function(expr) || is_call(expr, "function")) {
    builtins <- c(
      "tf_approx_linear",
      "tf_approx_spline",
      "tf_approx_none",
      "tf_approx_fill_extend",
      "tf_approx_locf",
      "tf_approx_nocb"
    )
    tf_ns <- topenv(environment(evaluator_label))
    for (b in builtins) {
      if (identical(fun, get(b, envir = tf_ns))) return(b)
    }
    return("<anonymous>")
  }
  as_label(expr)
}

# look up a function named `name`: in `env` first, then in `fallback`
# (if not empty), then in tf's namespace (and thereby its imports, base, the
# global environment and the search path)
lookup_evaluator <- function(name, env, fallback, call) {
  envs <- list(env, fallback, topenv(environment(lookup_evaluator)))
  for (e in envs) {
    if (is.null(e) || identical(e, emptyenv())) next
    fun <- get0(name, envir = e, mode = "function")
    if (!is.null(fun)) return(fun)
  }
  cli::cli_abort(
    "Can't find evaluator function {.val {name}}.",
    call = call
  )
}

# turn a user-supplied evaluator into a resolved (function, label) pair:
# * `value`: the evaluated argument (function, string, resolved pair or NULL)
# * `expr`: the expression (or quosure) that supplied it, for the label
# * `env`: where to look up a string, `fallback`: if `env` is empty
#   (e.g. for literal strings).
# Returns NULL for NULL input.
as_resolved_evaluator <- function(
  value,
  expr,
  env,
  fallback = NULL,
  call = caller_env()
) {
  if (is.null(value) || is_resolved_evaluator(value)) {
    return(value)
  }
  if (is.function(value)) {
    return(new_resolved_evaluator(value, evaluator_label(expr, value)))
  }
  if (is_string(value)) {
    fun <- lookup_evaluator(value, env, fallback, call = call)
    return(new_resolved_evaluator(fun, value))
  }
  cli::cli_abort(
    c(
      "{.arg evaluator} must be a function or the name of a function.",
      x = "Got {.obj_type_friendly {value}}."
    ),
    call = call
  )
}

# resolve a captured `evaluator` argument (a quosure from `enquo()`) in its
# own environment; `env` is the fallback for literal strings (the frame that
# called the user-facing function).
resolve_evaluator <- function(quo, env, call = caller_env()) {
  value <- eval_tidy(quo)
  as_resolved_evaluator(
    value,
    expr = quo,
    env = quo_get_env(quo),
    fallback = env,
    call = call
  )
}
