# R/ma_registry.R
.ma_method_registry <- new.env(parent = emptyenv())

#' Register a meta-analysis estimator
#' @param name Character scalar (key used in `ma_methods`)
#' @param fun  Function(dat) -> list(b, ci.lb, ci.ub, pval)
#' @param dependencies Character vector: "select_min", "select_max", "aggregate", "modeled"
#' @keywords internal
register_ma_method <- function(name,
                               fun,
                               dependencies = c("select_min",
                                                "select_max",
                                                "aggregate",
                                                "modeled")) {
  stopifnot(is.character(name), length(name) == 1, is.function(fun))
  .ma_method_registry[[name]] <- list(fun = fun, deps = dependencies)
}

# Old estimator keys and the keys that replace them. "hksj" read as if the
# Sidik-Jonkman tau-squared estimator were involved (as it is in the built-in
# "hk-sj"), which it is not: these are plain Knapp-Hartung intervals.
.ma_method_deprecated <- c(
  dl_hksj = "dl_hk",
  reml_hksj = "reml_hk",
  pm_hksj = "pm_hk"
)

#' Replace deprecated estimator keys by their current names
#'
#' The keys \code{"dl_hksj"}, \code{"reml_hksj"} and \code{"pm_hksj"} were
#' renamed to \code{"dl_hk"}, \code{"reml_hk"} and \code{"pm_hk"}. Old
#' scripts keep working: the old key is swapped for the new one with a
#' warning, and the results carry the new key.
#'
#' @param ma_methods Character vector of estimator keys.
#' @return \code{ma_methods} with deprecated keys replaced (duplicates removed).
#' @keywords internal
resolve_deprecated_ma_methods <- function(ma_methods) {
  is_old <- ma_methods %in% names(.ma_method_deprecated)
  if (!any(is_old)) {
    return(ma_methods)
  }
  old_keys <- unique(ma_methods[is_old])
  new_keys <- unname(.ma_method_deprecated[old_keys])
  warning("Estimator key(s) ", paste0("\"", old_keys, "\"", collapse = ", "),
          " are deprecated; use ", paste0("\"", new_keys, "\"", collapse = ", "),
          " instead. The estimator is the same, only the name changed.",
          call. = FALSE)
  ma_methods[is_old] <- unname(.ma_method_deprecated[ma_methods[is_old]])
  unique(ma_methods)
}

#' List available estimators
#'
#' @return Character vector with the keys of all registered meta-analytic
#'   methods, as accepted by the \code{ma_methods} argument of
#'   \code{\link{create_multiverse_specifications}}.
#' @examples
#' list_ma_methods()
#' @export
list_ma_methods <- function() names(as.list(.ma_method_registry))
