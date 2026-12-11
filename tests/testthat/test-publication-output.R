# Publication defaults of the fork-pipeline figures and the manuscript tables.
# Simulated data only; the expected table cells are computed by hand from the
# result rows.

warrant_pub <- function(txt = "prototype warrant") {
  list(basis = "convention-unresolved", text = txt)
}

sim_pub <- simulate_multiverse_data(n_studies = 40, es_per_study = 1:2,
                                    seed = 41)
cfg_pub <- domain_config(
  domain = "simulated_publication",
  forks = list(
    fork("comparator", "data", "changes_question", "clinical", warrant_pub(),
         column = "comparator",
         levels = list(wl = "wl", cau = "cau",
                       all_controls = c("wl", "cau", "other")),
         reference = "all_controls"),
    fork("rob_exclusion", "data", "uncertain", "analytic", warrant_pub(),
         column = "rob",
         levels = list(keep_all = c(0, 1), low_rob_only = 0)),
    fork("ma_method", "analysis", "uncertain", "analytic", warrant_pub(),
         levels = c("reml", "pm")),
    fork("dependency", "analysis", "uncertain", "analytic", warrant_pub(),
         levels = c("aggregate", "modeled"))
  ),
  estimand = list(population = "sim", intervention = "tx",
                  outcome = "y", timepoint = "post")
)
res_pub <- run_multiverse_grid(build_specification_grid(cfg_pub, sim_pub),
                               progress = FALSE)
inference_pub <- res_pub$results[res_pub$results$layer == "inference", ]

# --- labels -------------------------------------------------------------------

test_that("cell ids become readable labels, with or without user labels", {
  # no labels: keys lose the fork prefix and the underscores
  expect_equal(label_cells(c("comparator=wl", "comparator=all_controls")),
               c("WL", "All controls"))
  # labels by option key, also when a cell combines two forks
  expect_equal(
    label_cells("comparator=wl|format=grp",
                cell_labels = c(wl = "Waitlist", grp = "Group")),
    "Waitlist / Group"
  )
  # a label for the whole cell id wins over option labels
  expect_equal(
    label_cells("comparator=wl",
                cell_labels = c(wl = "Waitlist",
                                "comparator=wl" = "Waiting list")),
    "Waiting list"
  )
  # empty input and unnamed labels
  expect_equal(label_cells(character(0)), character(0))
  expect_error(label_cells("comparator=wl", cell_labels = "Waitlist"),
               "named character vector")
})

test_that("cells follow the order of the labels, unlabelled cells last", {
  cells <- c("comparator=all_controls", "comparator=cau", "comparator=wl")
  expect_equal(order_cells(cells), cells)
  expect_equal(
    order_cells(cells, c(wl = "Waitlist", all_controls = "Any control")),
    c("comparator=wl", "comparator=all_controls", "comparator=cau")
  )
})

test_that("colours are colour-blind safe and distinct for any number of options", {
  expect_equal(fork_option_colours(2), c("#0072B2", "#D55E00"))
  expect_equal(length(unique(fork_option_colours(8))), 8)
  # more options than the Okabe-Ito palette has: still one colour each
  expect_equal(length(unique(fork_option_colours(11))), 11)
})

test_that("specification rank breaks are whole numbers starting at 1", {
  expect_equal(specification_rank_breaks(c(1, 20)), c(1, 5, 10, 15, 20))
  # a panel with a single specification
  expect_equal(specification_rank_breaks(c(1, 1)), 1)
  # few specifications: every rank, and nothing outside the panel
  expect_equal(specification_rank_breaks(c(0.6, 3.4)), c(1, 2, 3))
  many <- specification_rank_breaks(c(-10, 250))
  expect_true(all(many == round(many)))
  expect_true(all(many >= 1 & many <= 250))
})

# --- figures ------------------------------------------------------------------

test_that("grid specification curve has publication defaults", {
  p <- plot_grid_spec_curve(res_pub, color_by = "ma_method")
  expect_s3_class(p, "ggplot")
  # journals set the title in the caption
  expect_null(p$labels$title)
  expect_match(p$labels$y, "Hedges' g")
  # colour-blind safe colours with readable legend text
  built <- ggplot2::ggplot_build(p)
  interval_colours <- unique(built$data[[2]]$colour)
  expect_setequal(interval_colours, c("#0072B2", "#D55E00"))
  # package keys are shown as words without any labels from the analyst
  colour_scale <- p$scales$get_scales("colour")
  expect_equal(colour_scale$name, "Estimator")
  expect_equal(unname(colour_scale$labels[c("pm", "reml")]),
               c("Paule-Mandel", "REML"))
  # the data keep the original cell ids; only the display changes
  expect_setequal(as.character(unique(p$data$cell_id)),
                  unique(inference_pub$cell_id))
  expect_equal(nrow(p$data), nrow(inference_pub))
  # it draws without error or warning
  expect_no_warning(ggplot2::ggplotGrob(p))
})

test_that("grid specification curve takes labels, panel order and a title", {
  cell_labels <- c(wl = "Waitlist", cau = "Care as usual",
                   all_controls = "Any control")
  p <- plot_grid_spec_curve(
    res_pub, color_by = "ma_method", cell_labels = cell_labels,
    color_labels = c(reml = "REML", pm = "Paule-Mandel"),
    color_title = "Estimator", title = "Simulated example",
    effect_label = "SMD"
  )
  expect_equal(levels(p$data$cell_id),
               c("comparator=wl", "comparator=cau", "comparator=all_controls"))
  expect_equal(p$labels$title, "Simulated example")
  expect_match(p$labels$y, "SMD")
  colour_scale <- p$scales$get_scales("colour")
  expect_equal(colour_scale$name, "Estimator")
  expect_equal(unname(colour_scale$labels[c("pm", "reml")]),
               c("Paule-Mandel", "REML"))
  expect_no_warning(ggplot2::ggplotGrob(p))

  expect_error(plot_grid_spec_curve(res_pub, color_labels = "REML"),
               "named character vector")
})

test_that("two-layer plot has no title or subtitle and names line and band", {
  p <- plot_two_layer(res_pub, "comparator=cau")
  expect_s3_class(p, "ggplot")
  expect_null(p$labels$title)
  expect_null(p$labels$subtitle)
  # line and band are named in a legend, not in text that can be cut off
  expect_equal(names(p$scales$get_scales("colour")$palette(1)),
               "Point estimates")
  expect_equal(names(p$scales$get_scales("fill")$palette(1)),
               "95% confidence limits")
  expect_no_warning(ggplot2::ggplotGrob(p))

  p_plain <- plot_two_layer(res_pub, "comparator=cau", title = "Care as usual",
                            show_key = FALSE)
  expect_equal(p_plain$theme$legend.position, "none")
  expect_equal(p_plain$labels$title, "Care as usual")
})

test_that("package keys have a wording; user labels win; unknown keys are humanized", {
  expect_equal(label_options(c("reml", "ma_method", "drop_high_rob")),
               c("REML", "Estimator", "Drop high risk of bias"))
  expect_equal(label_options(c("reml", "wl"), c(reml = "Restricted ML")),
               c("Restricted ML", "WL"))
  # short keys are abbreviations, longer ones become words
  expect_equal(humanize_key(c("cau", "all_controls", NA)),
               c("CAU", "All controls", NA))
  # every estimator the package registers on load has a wording (other
  # tests register their own estimators, so the keys are listed here)
  built_in <- c("bayesmeta", "uwls", "pet-peese", "waap",
                "pet-peese-corrected", "p-uniform", "pm", "fe",
                "three-level", "hk-sj", "rve", "reml")
  expect_true(all(built_in %in% names(default_display_labels())))
})

# --- tables -------------------------------------------------------------------

test_that("format_number() rounds to text without a negative zero", {
  expect_equal(format_number(c(0.456, 1, -0.001, -0.25), digits = 2),
               c("0.46", "1.00", "0.00", "-0.25"))
  expect_equal(format_number(NA_real_), NA_character_)
  expect_equal(format_number(41.6, digits = 0), "42")
})

test_that("table_effects() reproduces hand-computed cells", {
  tab <- table_effects(res_pub)
  expect_equal(names(tab),
               c("Estimand cell", "Specifications",
                 "Studies per specification", "Median g",
                 "10th to 90th percentile", "Range"))
  # one row per cell, traceable to the cell
  expect_equal(nrow(tab), length(unique(inference_pub$cell_id)))

  cau <- inference_pub[inference_pub$cell_id == "comparator=cau", ]
  row <- tab[tab[["Estimand cell"]] == "CAU", ]
  expect_equal(row$Specifications, as.character(nrow(cau)))
  expect_equal(row[["Median g"]], sprintf("%.2f", median(cau$b)))
  expect_equal(row$Range,
               sprintf("%.2f to %.2f", min(cau$b), max(cau$b)))
  expect_equal(row[["10th to 90th percentile"]],
               sprintf("%.2f to %.2f", quantile(cau$b, 0.1),
                       quantile(cau$b, 0.9)))
  # study counts come from the specifications of that cell
  study_range <- range(cau$k_studies)
  expected_studies <- if (study_range[1] == study_range[2]) {
    as.character(study_range[1])
  } else {
    paste(study_range[1], "to", study_range[2])
  }
  expect_equal(row[["Studies per specification"]], expected_studies)
})

test_that("grid results carry the number of studies per specification", {
  expect_true("k_studies" %in% names(res_pub$results))
  # counted by hand for the specifications that keep every study with a
  # care-as-usual comparator
  cau_all <- inference_pub[inference_pub$cell_id == "comparator=cau" &
                             inference_pub$rob_exclusion == "keep_all", ]
  n_studies_cau <- length(unique(sim_pub$study[sim_pub$comparator == "cau"]))
  expect_true(all(cau_all$k_studies == n_studies_cau))
})

test_that("table_effects() takes labels, order, header, digits and a cell subset", {
  tab <- table_effects(
    res_pub,
    cell_labels = c(wl = "Waitlist", cau = "Care as usual",
                    all_controls = "Any control"),
    cell_header = "Comparator", digits = 3, effect_label = "SMD"
  )
  expect_equal(tab$Comparator, c("Waitlist", "Care as usual", "Any control"))
  expect_true("Median SMD" %in% names(tab))
  expect_match(tab[["Median SMD"]][1], "^-?[0-9]+\\.[0-9]{3}$")

  one <- table_effects(res_pub, cells = "comparator=wl")
  expect_equal(nrow(one), 1)
  expect_error(table_effects(res_pub, cells = "comparator=none"),
               "No inference-layer results")
})

test_that("table_attribution() matches attribute_variance() cell by cell", {
  tab <- suppressWarnings(table_attribution(res_pub))
  expect_equal(names(tab),
               c("Estimand cell", "Decision", "Options", "SD alone (g)",
                 "SD with interactions (g)", "Share of variance (%)"))

  direct <- suppressWarnings(attribute_variance(res_pub,
                                                cell = "comparator=cau"))
  rows <- tab[tab[["Estimand cell"]] == "CAU", ]
  expect_equal(rows$Decision, label_options(direct$fork))
  expect_equal(rows$Options, as.character(direct$n_options))
  expect_equal(rows[["SD alone (g)"]], sprintf("%.2f", direct$sd_first))
  expect_equal(rows[["Share of variance (%)"]],
               sprintf("%.0f", 100 * direct$share_shapley))
  # Shapley shares add up to the whole variance of the cell (within rounding)
  expect_lte(abs(sum(as.numeric(rows[["Share of variance (%)"]])) - 100),
             nrow(rows))
})

test_that("table_attribution() takes labels, merged decisions and a cell subset", {
  tab <- suppressWarnings(table_attribution(
    res_pub, cells = "comparator=wl",
    combine = list(estimation = c("ma_method", "dependency")),
    cell_labels = c(wl = "Waitlist"),
    fork_labels = c(estimation = "Estimator and dependency",
                    rob_exclusion = "Risk of bias"),
    cell_header = "Comparator"
  ))
  expect_equal(unique(tab$Comparator), "Waitlist")
  expect_setequal(tab$Decision,
                  c("Estimator and dependency", "Risk of bias"))
  expect_error(table_attribution(res_pub, fork_labels = "Estimator"),
               "named character vector")
})

# --- use case script ----------------------------------------------------------

test_that("the installed use case runs and writes its figures and tables", {
  skip_on_cran() # runs a 60-specification multiverse and saves 600 dpi figures
  script <- system.file("examples", "use_case.R", package = "metaMultiverse")
  expect_true(nzchar(script))

  # The script is run in its own environment so its objects can be inspected
  # and nothing leaks into the test session. Its printed output is not of
  # interest here.
  use_case <- new.env()
  utils::capture.output(
    suppressWarnings(suppressMessages(source(script, local = use_case)))
  )
  written <- file.path(use_case$output_dir,
                       c(paste0("figure", 1:6, ".png"),
                         paste0("figure", 1:6, ".pdf"),
                         "table2.csv", "table3.csv"))
  expect_true(all(file.exists(written)))
  # the tables have one row per clinical question, in the order of the labels
  expect_equal(use_case$table2$Comparator,
               c("Waitlist", "Care as usual", "Any control"))
  # the simulated truth is 0.4 for care as usual and 0.2 higher for waitlist:
  # the multiverse recovers the order of the two questions
  median_g <- as.numeric(use_case$table2[["Median g"]])
  expect_gt(median_g[1], median_g[2])
  unlink(written)
})

# --- specification curve and vibration plot on grid results -------------------

test_that("plot_spec_curve() and plot_voe() check `cell` and labels", {
  expect_error(plot_spec_curve(res_pub, cell = "comparator=none",
                               interactive = FALSE),
               "No converged inference specs")
  expect_error(plot_voe(res_pub, cell = character(0), interactive = FALSE),
               "character vector of estimand cell ids")
  expect_error(plot_spec_curve(res_pub, interactive = FALSE,
                               labels = "Waitlist"),
               "named character vector")
  # these arguments have no meaning for results of the classic pipeline
  expect_error(plot_voe(inference_pub, cell = "comparator=cau",
                        interactive = FALSE),
               "run_multiverse_grid")
  expect_error(plot_spec_curve(inference_pub, labels = c(wl = "Waitlist"),
                               interactive = FALSE),
               "run_multiverse_grid")
})

test_that("decision panel: question forks first, options in declared order", {
  all_cells <- grid_cell_for_plot(res_pub)
  expect_equal(nrow(all_cells), nrow(inference_pub))
  expect_true(all(all_cells$layer == "inference"))
  forks_all <- forks_for_decision_panel(res_pub, all_cells)
  expect_equal(forks_all[1], "comparator")
  expect_true(all(c("rob_exclusion", "ma_method") %in% forks_all))

  # within one cell the fork that defines the cell is constant and drops out
  one_cell <- grid_cell_for_plot(res_pub, "comparator=cau")
  expect_false("comparator" %in% forks_for_decision_panel(res_pub, one_cell))

  # declared order (wl, cau, all_controls), not alphabetical
  expect_equal(
    declared_option_order(res_pub, "comparator", all_cells$comparator),
    c("wl", "cau", "all_controls")
  )
  # an option that was declared but lost every specification is not listed
  expect_equal(
    declared_option_order(res_pub, "comparator", c("cau", "wl", NA)),
    c("wl", "cau")
  )
})

test_that("plot_spec_curve() draws all cells together and one cell alone", {
  curve_all <- plot_spec_curve(
    res_pub, interactive = FALSE,
    labels = c(wl = "Waitlist", comparator = "Comparator")
  )
  expect_s3_class(curve_all, "ggplot")
  curve_one <- plot_spec_curve(res_pub, cell = "comparator=cau",
                               interactive = FALSE)
  expect_s3_class(curve_one, "ggplot")
  # heat by number of studies instead of colour by clinical question
  expect_s3_class(plot_spec_curve(res_pub, interactive = FALSE,
                                  color_by = "k"), "ggplot")
  expect_error(plot_spec_curve(res_pub, interactive = FALSE,
                               color_by = "rank"), "should be one of")
  expect_equal(whole_number_breaks(c(11, 13)), c(11, 12, 13))
  # a result in which only one cell survived needs no `cell`
  survivor <- res_pub
  survivor$results <- survivor$results[
    survivor$results$cell_id == "comparator=cau", ]
  expect_s3_class(plot_spec_curve(survivor, interactive = FALSE), "ggplot")
  # the classic axis limits still apply
  expect_equal(decision_curve_limits(inference_pub, ylim_lower = -1,
                                     ylim_upper = 2), c(-1, 2))
  automatic <- decision_curve_limits(inference_pub)
  expect_lt(automatic[1], min(inference_pub$ci.lb))
  expect_gt(automatic[2], max(inference_pub$ci.ub))
})

test_that("a selection of cells is drawn together, ranked among itself", {
  two <- c("comparator=wl", "comparator=cau")
  selected <- grid_cell_for_plot(res_pub, two)
  expect_setequal(unique(selected$cell_id), two)
  expect_equal(nrow(selected), sum(inference_pub$cell_id %in% two))
  # naming a cell twice does not duplicate its specifications
  expect_equal(nrow(grid_cell_for_plot(res_pub, c(two, two))), nrow(selected))
  # a cell without specifications is named in the error
  expect_error(grid_cell_for_plot(res_pub, c("comparator=wl",
                                              "comparator=none")),
               "comparator=none")

  expect_s3_class(plot_spec_curve(res_pub, cell = two, interactive = FALSE),
                  "ggplot")
  cloud <- plot_voe(res_pub, cell = two, interactive = FALSE)
  expect_setequal(as.character(unique(cloud$data$cell_id)), two)
})

test_that("interactive plots: one legend entry per cell that switches all its pieces", {
  cell_text <- c(wl = "Waitlist", cau = "Care as usual",
                 all_controls = "Any control")
  for (widget in list(
    plot_spec_curve(res_pub, labels = cell_text),
    plot_voe(res_pub, cell_labels = cell_text)
  )) {
    expect_s3_class(widget, "plotly")
    traces <- widget$x$data
    groups <- vapply(traces, function(trace) {
      if (is.null(trace$legendgroup)) NA_character_ else trace$legendgroup
    }, character(1))
    shown <- vapply(traces, function(trace) isTRUE(trace$showlegend),
                    logical(1))
    # exactly one entry per cell, carrying the readable label
    expect_setequal(groups[shown], unique(inference_pub$cell_id))
    expect_equal(sum(shown), 3)
    entry_names <- vapply(traces[shown], function(trace) trace$name,
                          character(1))
    expect_setequal(entry_names, unname(cell_text))
  }
  # the heat version has no cells in the legend and still builds
  expect_s3_class(plot_spec_curve(res_pub, color_by = "k"), "plotly")
})

test_that("plot_voe() on all cells: coloured by cell, no pooled percentiles", {
  cloud <- plot_voe(res_pub, interactive = FALSE,
                    cell_labels = c(wl = "Waitlist", cau = "Care as usual"))
  expect_equal(nrow(cloud$data),
               sum(inference_pub$k_studies >= 5 & !is.na(inference_pub$pval)))
  expect_null(cloud$labels$title)
  colour_scale <- cloud$scales$get_scales("colour")
  expect_equal(levels(cloud$data$cell_id),
               c("comparator=wl", "comparator=cau", "comparator=all_controls"))
  expect_equal(unname(colour_scale$labels["comparator=wl"]), "Waitlist")
  # no percentile lines: they would summarise across clinical questions
  layer_geoms <- vapply(cloud$layers, function(l) class(l$geom)[1],
                        character(1))
  expect_false("GeomVline" %in% layer_geoms)
  expect_no_error(ggplot2::ggplotGrob(cloud))
})

test_that("plot_voe() on one cell: its own percentiles, p floor, missing p", {
  cloud <- plot_voe(res_pub, cell = "comparator=cau", interactive = FALSE)
  cau <- inference_pub[inference_pub$cell_id == "comparator=cau" &
                         inference_pub$k_studies >= 5, ]
  expect_equal(nrow(cloud$data), nrow(cau))
  layer_geoms <- vapply(cloud$layers, function(l) class(l$geom)[1],
                        character(1))
  expect_true("GeomVline" %in% layer_geoms)
  # tiny p-values are drawn at the floor, the stored p-value is untouched
  expect_true(all(cloud$data$p_drawn >= 1e-10))
  expect_equal(cloud$data$pval, cau$pval)
  expect_no_error(ggplot2::ggplotGrob(cloud))

  # a specification without a p-value is left out, and said so
  no_p <- res_pub
  first_cau <- which(no_p$results$cell_id == "comparator=cau" &
                       no_p$results$layer == "inference")[1]
  no_p$results$pval[first_cau] <- NA
  expect_warning(
    cloud_no_p <- plot_voe(no_p, cell = "comparator=cau", interactive = FALSE),
    "1 of .* specifications have no `pval`"
  )
  expect_equal(nrow(cloud_no_p$data), nrow(cau) - 1)

  # a cutoff above every study count leaves nothing to draw
  expect_error(plot_voe(res_pub, cutoff = 1000, interactive = FALSE),
               "at least 1000 studies")
})

test_that("p-value axis: powers of ten, floor marked, plain text for plotly", {
  short <- voe_p_axis(-4, floor_exponent = -10, any_floored = FALSE)
  expect_equal(short$breaks, 10^(0:-4))
  long <- voe_p_axis(-10, floor_exponent = -10, any_floored = TRUE,
                     plain_text = TRUE)
  expect_equal(long$breaks, 10^seq(0, -10, by = -2))
  expect_equal(long$labels[c(1, 2, 6)], c("1", "0.01", "<= 1e-10"))
})

test_that("classic results are drawn as before", {
  # the wording of the classic pipeline's figures must not change
  classic <- data.frame(
    b = c(0.2, 0.3, 0.4), ci.lb = c(0.1, 0.2, 0.3), ci.ub = c(0.3, 0.4, 0.5),
    pval = c(0.01, 0.02, 0.03), k = c(10, 12, 14),
    ma_method = c("reml", "pm", "reml"),
    dependency = c("aggregate", "aggregate", "modeled")
  )
  cloud <- plot_voe(classic, interactive = FALSE)
  expect_equal(cloud$labels$x, "Effect Size")
  expect_match(as.character(cloud$labels$title), "3 meta-analyses")
})

test_that("plot_spec_curve() draws results where quantiles of k coincide", {
  # 12 different k, but most specifications share k = 30, so several of the
  # nine quantile breaks are equal
  k <- c(rep(30, 30), 5:15)
  many_k <- data.frame(
    b = seq(0.1, 0.5, length.out = length(k)), pval = 0.01, k = k,
    ma_method = rep(c("reml", "pm"), length.out = length(k))
  )
  many_k$ci.lb <- many_k$b - 0.1
  many_k$ci.ub <- many_k$b + 0.1
  expect_s3_class(
    plot_spec_curve(many_k, interactive = FALSE, factors = "ma_method"),
    "ggplot"
  )
})
