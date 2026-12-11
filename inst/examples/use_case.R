# Use case: a small multiverse meta-analysis on simulated data, from the
# data to manuscript-ready figures and tables.
#
# Purpose: the worked example of the software article. It shows the fork
#   pipeline end to end and that figures and tables need no restyling.
# Inputs:  none. The data are simulated with a fixed seed.
# Outputs: figure1 to figure6 (.png and .pdf), table2.csv and table3.csv in
#   `output_dir`, and the printed results in the console.
# Run:     source(system.file("examples", "use_case.R",
#                             package = "metaMultiverse"), echo = TRUE)
# Needs metaMultiverse 0.4.4 or later.
library(metaMultiverse)
packageVersion("metaMultiverse")

# Where the figures and tables are written. A temporary folder by default so
# that running the example never overwrites files in the working directory.
output_dir <- tempdir()

# ---- Data: simulated, so the true effect is known (0.4, +0.2 for waitlist) --

dat <- simulate_multiverse_data(n_studies = 40, es_per_study = 1:2, seed = 7)
dat <- add_plausibility_flags(dat, high_rob = dat$rob == 1, reference = "all")
dim(dat); length(unique(dat$study)); table(dat$comparator)

cfg <- domain_config(
  domain = "simulated_demo",
  forks = list(
    fork("comparator", type = "data", decision = "changes_question",
         family = "clinical", column = "comparator",
         levels = list(wl = "wl", cau = "cau",
                       all_controls = c("wl", "cau", "other")),
         reference = "all_controls",
         justification = list(
           basis = "citation",
           text = "Control condition changes the clinical question",
           citation = "Cuijpers et al. 2019")),
    plausibility_fork(),
    fork("ma_method", type = "analysis", decision = "uncertain",
         family = "analytic",
         levels = c("reml", "pm", "three-level", "rve"), reference = "reml",
         justification = "All defensible estimators; ranking unresolved"),
    fork("dependency", type = "analysis", decision = "uncertain",
         family = "analytic", levels = c("aggregate", "modeled"),
         reference = "aggregate",
         justification = "Both defensible dependency strategies"),
    fork("model_type", type = "analysis", decision = "indefensible",
         family = "analytic",
         levels = c("random_effects", "fixed_effect"),
         reference = "random_effects",
         overrides = list(fixed_effect = list(ma_method = "fe")),
         justification = list(
           basis = "citation",
           text = "Fixed-effect under clear heterogeneity is indefensible; quantified in the bias layer only",
           citation = "Borenstein et al. 2010"))
  ),
  estimand = list(population = "simulated adults",
                  intervention = "simulated psychotherapy",
                  outcome = "symptoms", timepoint = "post-treatment")
)

print(warrant_table(cfg)[, c("element", "name", "decision", "family", "basis")])
grid <- build_specification_grid(cfg, dat)
print(table(grid$layer, grid$cell_id))
print(table(grid$ma_method, grid$dependency))
t0 <- Sys.time()
res <- run_multiverse_grid(grid, rho = 0.6, progress = FALSE)
print(Sys.time() - t0)

print(attrition_summary(res))
print(as.data.frame(summarize_effects(res)))
try(assert_single_estimand(res$results, "a pooled median"))
str(summarize_divergence(res), max.level = 1)
print(fragility_metrics(res, cell = "comparator=cau")[c("m1", "m2", "m3")])
# reml and pm run on aggregated effects, three-level and rve model the
# dependency, so the two forks cannot be told apart and are attributed jointly
print(as.data.frame(attribute_variance(
  res, cell = "comparator=cau",
  combine = list(estimation = c("ma_method", "dependency")))[
  , c("fork", "n_options", "sd_total", "share_shapley")]))
print(fork_contrast(res, fork = "ma_method", level = "pm")$summary)
print(partition_divergence(res)[c("sd_between", "sd_within", "between_share")])

bias <- res$results[res$results$layer == "bias", ]
print(bias[, c("cell_id", "model_type", "ma_method_used", "b", "ci.lb", "ci.ub")])

# ---- Labels: said once, used by every figure and table ----------------------
# The order of the labels is the order of the panels and of the table rows.
comparator_labels <- c(wl = "Waitlist",
                       cau = "Care as usual",
                       all_controls = "Any control")
dependency_labels <- c(
  aggregate = "Aggregated per study (REML, Paule-Mandel)",
  modeled = "Modelled (three-level, robust variance)")
# reml and pm run on aggregated effects, three-level and rve model the
# dependency, so the two forks are reported as one decision (see above)
estimation <- list(estimation = c("ma_method", "dependency"))
decision_labels <- c(estimation = "Estimator and dependency handling",
                     plausibility = "Plausibility of effect sizes")

# ---- Figures: package defaults, no restyling --------------------------------
library(ggplot2)

# Figure 1: specification curve per clinical question
fig1 <- plot_grid_spec_curve(res,
                             cell_labels = comparator_labels,
                             color_labels = dependency_labels,
                             color_title = "Dependent effect sizes") +
  # two long legend entries fit the page width only below each other
  guides(colour = guide_legend(nrow = 2))
ggsave(file.path(output_dir, "figure1.png"), fig1,
       width = 7.5, height = 4.3, dpi = 600)
ggsave(file.path(output_dir, "figure1.pdf"), fig1, width = 7.5, height = 4.3)

# Figure 2: specification variation and estimation uncertainty in one cell
fig2 <- plot_two_layer(res, "comparator=cau")
ggsave(file.path(output_dir, "figure2.png"), fig2,
       width = 5, height = 3.6, dpi = 600)
ggsave(file.path(output_dir, "figure2.pdf"), fig2, width = 5, height = 3.6)

# Figures 3 and 4: the specification curve with its decision panel, so each
# estimate can be traced to the options that produced it. First all
# specifications together (the comparator rows say which clinical question
# an estimate answers), then one principled multiverse on its own.
fig3 <- plot_spec_curve(res, interactive = FALSE)
ggsave(file.path(output_dir, "figure3.png"), fig3,
       width = 7.5, height = 6.5, dpi = 600)
ggsave(file.path(output_dir, "figure3.pdf"), fig3, width = 7.5, height = 6.5)

fig4 <- plot_spec_curve(res, cell = "comparator=cau", interactive = FALSE)
ggsave(file.path(output_dir, "figure4.png"), fig4,
       width = 7.5, height = 6, dpi = 600)
ggsave(file.path(output_dir, "figure4.pdf"), fig4, width = 7.5, height = 6)

# Figures 5 and 6: vibration of effects (estimate against p-value), again
# for all specifications and for one principled multiverse
fig5 <- plot_voe(res, interactive = FALSE, cell_labels = comparator_labels)
ggsave(file.path(output_dir, "figure5.png"), fig5,
       width = 5, height = 4, dpi = 600)
ggsave(file.path(output_dir, "figure5.pdf"), fig5, width = 5, height = 4)

fig6 <- plot_voe(res, cell = "comparator=cau", interactive = FALSE)
ggsave(file.path(output_dir, "figure6.png"), fig6,
       width = 5, height = 3.6, dpi = 600)
ggsave(file.path(output_dir, "figure6.pdf"), fig6, width = 5, height = 3.6)

# ---- Tables: formatted by the package ---------------------------------------
table2 <- table_effects(res, cell_labels = comparator_labels,
                        cell_header = "Comparator")
print(table2, row.names = FALSE)
write.csv(table2, file.path(output_dir, "table2.csv"), row.names = FALSE)

# Fork: the warnings of attribute_variance() name decisions that cannot be
# told apart. They are shown here on purpose; the tie between estimator and
# dependency handling is already resolved by `combine`.
table3 <- table_attribution(res, combine = estimation,
                            cell_labels = comparator_labels,
                            fork_labels = decision_labels,
                            cell_header = "Comparator")
print(table3, row.names = FALSE)
write.csv(table3, file.path(output_dir, "table3.csv"), row.names = FALSE)

# heterogeneity between specifications per clinical question
print(sapply(names(comparator_labels), function(option) {
  fragility_metrics(res, cell = paste0("comparator=", option))$m2$spec_i2
}))

# ---- Session: package versions behind these results -------------------------
list.files(output_dir, pattern = "^(figure|table)[0-9]")
sessionInfo()
