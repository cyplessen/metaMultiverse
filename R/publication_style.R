# ABOUTME: Shared look of the fork-pipeline figures: a print theme, a
# ABOUTME: colour-blind safe palette and readable labels for estimand cells
# ABOUTME: and fork options. Used by plot_grid_spec_curve(), plot_two_layer()
# ABOUTME: and the table helpers so figures and tables speak the same words.

#' Print theme for multiverse figures
#'
#' A plain theme for figures that go into a manuscript: black axis text, light
#' horizontal gridlines only, bold facet labels without a grey box, and the
#' legend below the panel. \code{\link{plot_grid_spec_curve}} and
#' \code{\link{plot_two_layer}} use it by default; add it to any other ggplot
#' to give all figures of a paper the same look.
#'
#' Why this exists: the ggplot2 defaults are made for the screen. In print
#' their grey axis text and small strips are hard to read, and every paper
#' script ended up carrying its own restyling code.
#'
#' Fork: the theme could also drop the panel border (as
#' \code{ggplot2::theme_minimal()} does). The border is kept because it
#' separates neighbouring facets, which specification curves per estimand
#' cell always have.
#'
#' @param base_size Base font size in points. Default 11, which stays
#'   readable when a figure is placed at single-column width.
#' @return A ggplot2 theme object.
#' @examples
#' library(ggplot2)
#' ggplot(mtcars, aes(wt, mpg)) +
#'   geom_point() +
#'   theme_multiverse()
#' @export
theme_multiverse <- function(base_size = 11) {
  ggplot2::theme_bw(base_size = base_size) +
    ggplot2::theme(
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major.x = ggplot2::element_blank(),
      strip.background = ggplot2::element_blank(),
      strip.text = ggplot2::element_text(face = "bold", size = base_size),
      axis.title = ggplot2::element_text(size = base_size),
      axis.text = ggplot2::element_text(colour = "black"),
      legend.position = "bottom",
      legend.title = ggplot2::element_text(size = base_size - 1),
      legend.text = ggplot2::element_text(size = base_size - 1),
      # the legend belongs to the panel: keep it close instead of floating
      # in the margin
      legend.margin = ggplot2::margin(0, 0, 0, 0),
      legend.box.spacing = ggplot2::unit(4, "pt"),
      legend.key = ggplot2::element_blank(),
      plot.subtitle = ggplot2::element_text(size = base_size - 1),
      plot.caption = ggplot2::element_text(hjust = 0, size = base_size - 2)
    )
}

#' Colour-blind safe colours for the options of a fork
#'
#' Returns the Okabe-Ito colours, which stay distinguishable under the common
#' forms of colour blindness and in greyscale print. They replace the ggplot2
#' default hues, whose red and green are confused by about 1 in 12 men.
#'
#' Fork: for more than eight options no qualitative palette stays readable,
#' so the function then falls back to the viridis scale, which is ordered
#' but still colour-blind safe.
#'
#' @param n Number of colours needed.
#' @return Character vector of \code{n} hex colours.
#' @references
#' Okabe, M., & Ito, K. (2008). Color universal design: How to make figures
#' and presentations that are friendly to colorblind people.
#' \url{https://jfly.uni-koeln.de/color/}
#' @examples
#' metaMultiverse:::fork_option_colours(3)
#' @keywords internal
fork_option_colours <- function(n) {
  # blue and vermillion first: the pair with the strongest contrast, so the
  # most common case (two options) is also the clearest
  # The order after the first three keeps neighbouring colours apart under
  # red-green colour blindness (checked with a colour-difference validator).
  okabe_ito <- c("#0072B2", "#D55E00", "#009E73", "#CC79A7",
                 "#E69F00", "#56B4E9", "#F0E442", "#000000")
  if (n <= length(okabe_ito)) {
    return(okabe_ito[seq_len(n)])
  }
  viridis::viridis(n)
}

#' Wording of the keys the package itself defines
#'
#' Estimators, dependency strategies and the built-in forks have keys that
#' are written for the code (\code{reml}, \code{ma_method},
#' \code{drop_high_rob}). Figures and tables show this wording instead, so
#' the common case needs no labels from the analyst. Keys of the analyst's
#' own forks (comparators, populations, ...) are not known here and are
#' labelled through the label arguments of the plot and table functions.
#'
#' @return Named character vector: key = wording.
#' @keywords internal
default_display_labels <- function() {
  c(
    # forks
    ma_method = "Estimator",
    dependency = "Dependent effect sizes",
    plausibility = "Implausible effect sizes",
    model_type = "Model type",
    # estimators
    reml = "REML",
    reml_z = "REML (z interval)",
    reml_hk = "REML (Knapp-Hartung)",
    pm = "Paule-Mandel",
    pm_hk = "Paule-Mandel (Knapp-Hartung)",
    dl = "DerSimonian-Laird",
    dl_hk = "DerSimonian-Laird (Knapp-Hartung)",
    `hk-sj` = "Hartung-Knapp-Sidik-Jonkman",
    fe = "Fixed effect",
    `three-level` = "Three-level model",
    rve = "Robust variance estimation",
    `pet-peese` = "PET-PEESE",
    `pet-peese-corrected` = "PET-PEESE (corrected)",
    `p-uniform` = "p-uniform*",
    uwls = "UWLS",
    waap = "WAAP",
    bayesmeta = "Bayesian random effects",
    # dependency strategies
    aggregate = "Aggregated per study",
    modeled = "Modelled",
    select_max = "Largest effect per study",
    select_min = "Smallest effect per study",
    ignore = "Ignored",
    # options of plausibility_fork()
    keep_all = "Keep all",
    drop_underpowered = "Drop underpowered",
    drop_high_rob = "Drop high risk of bias",
    drop_two_plus_flagged = "Drop if two or more flags",
    drop_any_flagged = "Drop if any flag",
    # model type
    random_effects = "Random effects",
    fixed_effect = "Fixed effect"
  )
}

#' Readable text for a key used in the code
#'
#' Turns \code{"all_controls"} into \code{"All controls"}: underscores become
#' spaces and the first letter is capitalised. Keys of up to three letters
#' are abbreviations (\code{"cau"}, \code{"wl"}) and are written in capitals,
#' because "Cau" reads like a word that does not exist. Keys are written for
#' the code; a figure or table needs words.
#'
#' @param x Character vector of keys.
#' @return Character vector of the same length.
#' @examples
#' metaMultiverse:::humanize_key(c("all_controls", "ma_method", "cau"))
#' @keywords internal
humanize_key <- function(x) {
  x <- as.character(x)
  is_abbreviation <- !is.na(x) & nchar(x) <= 3 & !grepl("[_ ]", x)
  words <- gsub("_", " ", x)
  out <- paste0(toupper(substr(words, 1, 1)), substr(words, 2, nchar(words)))
  out[is_abbreviation] <- toupper(x[is_abbreviation])
  out[is.na(x)] <- NA_character_
  out
}

#' Display labels for estimand cells
#'
#' Translates cell ids such as \code{"comparator=wl|format=grp"} into the
#' text shown on facet strips and in tables.
#'
#' A label can be given for a whole cell id
#' (\code{c("comparator=wl" = "Waitlist")}) or for a single option key
#' (\code{c(wl = "Waitlist")}); the second form is shorter when cells combine
#' several forks, because each option is labelled once. Whatever has no label
#' is made readable with \code{humanize_key()}. Options of different forks
#' are joined by \code{" / "}.
#'
#' @param cell_ids Character vector of cell ids.
#' @param cell_labels \code{NULL} or a named character vector of labels.
#' @return Character vector of labels, one per cell id.
#' @examples
#' metaMultiverse:::label_cells(
#'   c("comparator=wl", "comparator=all_controls"),
#'   cell_labels = c(wl = "Waitlist")
#' )
#' @keywords internal
label_cells <- function(cell_ids, cell_labels = NULL) {
  check_named_labels(cell_labels, "cell_labels")
  vapply(cell_ids, function(cell_id) {
    if (cell_id %in% names(cell_labels)) {
      return(cell_labels[[cell_id]])
    }
    option_keys <- cell_option_keys(cell_id)
    option_text <- label_options(option_keys, cell_labels)
    paste(option_text, collapse = " / ")
  }, character(1), USE.NAMES = FALSE)
}

# The option keys of a cell id: "comparator=wl|format=grp" -> c("wl", "grp")
cell_option_keys <- function(cell_id) {
  parts <- strsplit(cell_id, "|", fixed = TRUE)[[1]]
  sub("^[^=]*=", "", parts)
}

#' Display labels for forks and fork options
#'
#' The wording is looked up in three places, in this order: the labels given
#' by the analyst, the wording the package has for its own keys
#' (\code{default_display_labels()}), and \code{humanize_key()}.
#'
#' @param option_keys Character vector of fork names or option keys.
#' @param option_labels \code{NULL} or a named character vector
#'   (key = label).
#' @return Character vector of labels, one per key.
#' @examples
#' metaMultiverse:::label_options(c("reml", "wl", "all_controls"),
#'                                c(wl = "Waitlist"))
#' @keywords internal
label_options <- function(option_keys, option_labels = NULL) {
  option_keys <- as.character(option_keys)
  out <- humanize_key(option_keys)
  package_labels <- default_display_labels()
  has_default <- option_keys %in% names(package_labels)
  out[has_default] <- unname(package_labels[option_keys[has_default]])
  has_label <- option_keys %in% names(option_labels)
  out[has_label] <- unname(option_labels[option_keys[has_label]])
  out
}

#' Order of estimand cells in a figure or table
#'
#' Cells named in \code{cell_labels} come first, in the order they are named
#' there, so the analyst decides the order of panels and rows by the order of
#' the labels. The remaining cells follow in alphabetical order.
#'
#' @param cell_ids Character vector of cell ids (duplicates allowed).
#' @param cell_labels \code{NULL} or a named character vector of labels, see
#'   \code{label_cells()}.
#' @return Character vector of the unique cell ids, in display order.
#' @keywords internal
order_cells <- function(cell_ids, cell_labels = NULL) {
  cells <- sort(unique(cell_ids))
  if (is.null(cell_labels)) {
    return(cells)
  }
  position <- vapply(cells, function(cell_id) {
    # a label for the whole cell id counts first, then the first option key
    candidates <- c(cell_id, cell_option_keys(cell_id))
    found <- match(candidates, names(cell_labels))
    found <- found[!is.na(found)]
    if (length(found) == 0) Inf else found[1]
  }, numeric(1))
  cells[order(position)]
}

# Labels are looked up by name, so an unnamed vector is always a mistake
check_named_labels <- function(labels, argument) {
  if (is.null(labels)) {
    return(invisible(TRUE))
  }
  if (!is.character(labels) || is.null(names(labels)) ||
      any(!nzchar(names(labels)))) {
    stop("`", argument, "` must be a named character vector, ",
         "for example c(wl = \"Waitlist\").", call. = FALSE)
  }
  invisible(TRUE)
}

#' Point size for a specification curve
#'
#' Few specifications get large points that survive print; with many
#' specifications large points would merge into a band, so they shrink.
#'
#' Fork: the thresholds (50 and 200 specifications in the fullest panel) are
#' a judgement from figures at 19 cm width, not a derived rule.
#'
#' @param n_specs_per_panel Number of specifications in the fullest panel.
#' @return Point size for \code{ggplot2::geom_point()}.
#' @keywords internal
curve_point_size <- function(n_specs_per_panel) {
  if (n_specs_per_panel <= 50) {
    return(1.8)
  }
  if (n_specs_per_panel <= 200) {
    return(1.2)
  }
  0.8
}

# Whole-number axis breaks for specification ranks: there is no
# specification 2.5 and no specification 0. Up to ten specifications every
# rank gets a break; beyond that the breaks are 1 and round numbers
# (1, 5, 10, 15, 20), because the curve starts at specification 1.
specification_rank_breaks <- function(limits) {
  last_rank <- floor(limits[2])
  if (last_rank <= 10) {
    return(seq_len(max(last_rank, 1)))
  }
  round_breaks <- pretty(limits)
  step <- round_breaks[2] - round_breaks[1]
  # a round break closer to 1 than one step would crowd the first label
  keep <- round_breaks >= step & round_breaks <= limits[2] &
    round_breaks == round(round_breaks)
  c(1, round_breaks[keep])
}
