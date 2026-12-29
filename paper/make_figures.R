# Figure generator for the predictset R Journal paper.
#
# Draws six PDF figures into paper/figures/ and writes every number the paper and
# slides quote into paper/rj_submit/data/results.csv. Run from the package root:
#   Rscript paper/make_figures.R
#
# Coverage and width depend on the sample and on the random split, so methods are
# compared by averages over many data sets, never on one.

suppressPackageStartupMessages({
  devtools::load_all(".", quiet = TRUE)
  library(ggplot2)
  library(showtext)
})

# Helvetica via showtext for reliable embedding.
font_add("HelveticaNeue",
         regular = "/System/Library/Fonts/Helvetica.ttc",
         bold = "/System/Library/Fonts/Helvetica.ttc",
         italic = "/System/Library/Fonts/Helvetica.ttc")
showtext_auto()
showtext_opts(dpi = 300)

fig_dir <- "paper/figures"
if (!dir.exists(fig_dir)) dir.create(fig_dir, recursive = TRUE)
reps <- 200

results <- data.frame(name = character(), value = numeric())
keep <- function(name, value) {
  results <<- rbind(results, data.frame(name = name, value = value))
  cat(sprintf("%-32s %s\n", name, format(value, digits = 5)))
}

# Three colours of the Okabe-Ito palette.
ok_blue   <- "#0072B2"
ok_green  <- "#009E73"
ok_red    <- "#D55E00"

fam <- "HelveticaNeue"

theme_wp <- function(base_size = 10) {
  theme_bw(base_size = base_size, base_family = fam) +
    theme(
      plot.title = element_blank(),
      plot.subtitle = element_blank(),
      plot.caption = element_blank(),
      panel.border = element_blank(),
      panel.grid.minor = element_blank(),
      panel.grid.major.x = element_blank(),
      panel.grid.major.y = element_line(linewidth = 0.25, colour = "grey85"),
      axis.line = element_line(linewidth = 0.35, colour = "grey25"),
      axis.ticks = element_line(linewidth = 0.35, colour = "grey25"),
      axis.ticks.length = unit(2.5, "pt"),
      axis.text = element_text(size = base_size, colour = "grey20"),
      axis.title = element_text(size = base_size, colour = "grey20"),
      legend.position = "bottom",
      legend.title = element_blank(),
      legend.text = element_text(size = base_size - 1, family = fam),
      legend.key.height = unit(10, "pt"),
      legend.key.width = unit(22, "pt"),
      legend.spacing.x = unit(10, "pt"),
      legend.margin = margin(4, 0, 0, 0),
      plot.margin = margin(6, 10, 6, 6)
    )
}

# -----------------------------------------------------------------------------
# Figure 1: split conformal intervals on heteroscedastic 1D data.
# -----------------------------------------------------------------------------
set.seed(20260418)
n_train <- 400
x_tr <- matrix(runif(n_train, 0, 10), ncol = 1)
y_tr <- sin(x_tr[, 1]) + rnorm(n_train, sd = 0.15 + 0.25 * x_tr[, 1])
x_new <- matrix(seq(0.1, 9.9, length.out = 200), ncol = 1)
y_new <- sin(x_new[, 1]) + rnorm(200, sd = 0.15 + 0.25 * x_new[, 1])

res_abs <- conformal_split(x_tr, y_tr, model = y ~ ., x_new = x_new,
                           alpha = 0.10, score_type = "absolute", seed = 1)
res_norm <- conformal_split(x_tr, y_tr, model = y ~ ., x_new = x_new,
                            alpha = 0.10, score_type = "normalized", seed = 1)

df_train <- data.frame(x = x_tr[, 1], y = y_tr)
df_abs <- data.frame(
  x = x_new[, 1], pred = res_abs$pred,
  lower = res_abs$lower, upper = res_abs$upper,
  y_new = y_new, score = "Absolute residual"
)
df_norm <- data.frame(
  x = x_new[, 1], pred = res_norm$pred,
  lower = res_norm$lower, upper = res_norm$upper,
  y_new = y_new, score = "Normalised residual"
)
df_fig1 <- rbind(df_abs, df_norm)
df_fig1$score <- factor(df_fig1$score,
                        levels = c("Absolute residual", "Normalised residual"))

p1 <- ggplot() +
  geom_point(data = df_train, aes(x = x, y = y),
             colour = "grey70", size = 0.6, alpha = 0.6) +
  geom_ribbon(data = df_fig1,
              aes(x = x, ymin = lower, ymax = upper, fill = score),
              alpha = 0.25) +
  geom_line(data = df_fig1, aes(x = x, y = pred, colour = score),
            linewidth = 0.6) +
  scale_colour_manual(values = c(ok_blue, ok_red)) +
  scale_fill_manual(values = c(ok_blue, ok_red)) +
  facet_wrap(~ score, ncol = 2) +
  scale_x_continuous(breaks = seq(0, 10, 2)) +
  labs(x = "x", y = "y") +
  theme_wp(base_size = 10) +
  theme(legend.position = "none",
        strip.background = element_blank(),
        strip.text = element_text(size = 10, family = fam, colour = "grey20"))

ggsave(file.path(fig_dir, "fig1_heteroscedastic.pdf"),
       p1, width = 5.5, height = 3.2, device = cairo_pdf)

keep("hetero_split_width", mean(interval_width(res_abs)))
keep("hetero_norm_narrowest", min(interval_width(res_norm)))
keep("hetero_norm_widest", max(interval_width(res_norm)))
hetero_once <- function(seed) {
  set.seed(seed)
  draw <- function(n) {
    x <- matrix(runif(n, 0, 10), ncol = 1)
    list(x = x, y = sin(x[, 1]) + rnorm(n, sd = 0.15 + 0.25 * x[, 1]))
  }
  train <- draw(400)
  test <- draw(400)
  one <- function(score) {
    fit <- suppressWarnings(conformal_split(train$x, train$y, model = y ~ ., x_new = test$x,
                                            alpha = 0.10, score_type = score, seed = seed))
    c(coverage(fit, test$y), mean(interval_width(fit)))
  }
  c(one("absolute"), one("normalized"))
}
hetero <- rowMeans(vapply(seq_len(reps), hetero_once, numeric(4)))
keep("hetero_split_mean_coverage", hetero[1])
keep("hetero_split_mean_width", hetero[2])
keep("hetero_norm_mean_coverage", hetero[3])
keep("hetero_norm_mean_width", hetero[4])

# -----------------------------------------------------------------------------
# Figure 2 and Table 1: three methods, small and larger samples.
# -----------------------------------------------------------------------------
draw_compare <- function(n) {
  x <- matrix(rnorm(n * 4), ncol = 4)
  list(x = x, y = 1.5 * x[, 1] + 0.5 * x[, 2]^2 + rnorm(n))
}
compare_once <- function(seed, n) {
  set.seed(seed)
  train <- draw_compare(n)
  test <- draw_compare(400)
  out <- conformal_compare(train$x, train$y, model = y ~ ., x_new = test$x,
                           y_new = test$y, methods = c("split", "cv", "jackknife"),
                           alpha = 0.10, seed = seed)
  data.frame(n = n, seed = seed, out)
}
cmp <- do.call(rbind, lapply(c(60, 500), function(n) {
  do.call(rbind, lapply(seq_len(reps), compare_once, n = n))
}))
for (n in c(60, 500)) for (m in c("split", "cv", "jackknife")) {
  one <- cmp[cmp$n == n & cmp$method == m, ]
  keep(sprintf("compare_%d_%s_coverage", n, m), mean(one$coverage))
  keep(sprintf("compare_%d_%s_width", n, m), mean(one$mean_width))
}
for (n in c(60, 500)) {
  split <- cmp$mean_width[cmp$n == n & cmp$method == "split"]
  cv <- cmp$mean_width[cmp$n == n & cmp$method == "cv"]
  keep(sprintf("compare_%d_cv_saving", n), 1 - mean(cv) / mean(split))
  keep(sprintf("compare_%d_split_narrower", n), mean(split < cv))
}

cmp_df <- cmp
cmp_df$label <- factor(c(split = "Split conformal", cv = "CV+", jackknife = "Jackknife+")[cmp_df$method],
                       levels = c("Split conformal", "CV+", "Jackknife+"))
cmp_df$sample <- factor(sprintf("%d training rows", cmp_df$n),
                        levels = c("60 training rows", "500 training rows"))
p2 <- ggplot(cmp_df, aes(x = label, y = mean_width)) +
  geom_boxplot(width = 0.5, fill = ok_blue, alpha = 0.25, colour = ok_blue,
               outlier.size = 0.4, linewidth = 0.4) +
  stat_summary(fun = mean, geom = "point", size = 1.8, colour = "grey10") +
  facet_wrap(~ sample) +
  labs(x = NULL, y = "Mean interval width") +
  theme_wp(base_size = 10) +
  theme(strip.background = element_blank(),
        strip.text = element_text(size = 10, family = fam, colour = "grey20"),
        axis.text.x = element_text(size = 8.5))

ggsave(file.path(fig_dir, "fig2_compare.pdf"),
       p2, width = 5.5, height = 3.2, device = cairo_pdf)

# -----------------------------------------------------------------------------
# Figure 3: APS prediction set sizes across difficulty deciles.
# -----------------------------------------------------------------------------
set.seed(20260418)
n_cls <- 900
K <- 3
# Three classes with overlapping but distinguishable regions. The overlap
# region in the middle should yield prediction sets of size >1; the tails
# should yield size 1.
z <- matrix(rnorm(n_cls * 2), ncol = 2)
latent <- z[, 1] + 0.5 * z[, 2] + rnorm(n_cls, sd = 0.4)
y_cls <- factor(ifelse(latent > 1.0, "A",
                ifelse(latent < -1.0, "C", "B")),
                levels = c("A", "B", "C"))

to_df <- function(x) {
  df <- as.data.frame(x)
  names(df) <- paste0("V", seq_len(ncol(x)))
  df
}

clf <- make_model(
  train_fun = function(x, y) {
    ranger::ranger(y ~ ., data = cbind(data.frame(y = y), to_df(x)),
                   probability = TRUE, num.trees = 200, seed = 1)
  },
  predict_fun = function(object, x_new) {
    predict(object, data = to_df(x_new))$predictions
  },
  type = "classification"
)

idx_train <- seq_len(600)
idx_test <- setdiff(seq_len(n_cls), idx_train)
# APS is randomised (Romano, Sesia and Candes 2020); seed for reproducibility.
res_aps <- conformal_aps(z[idx_train, ], y_cls[idx_train], model = clf,
                         x_new = z[idx_test, ], alpha = 0.10, seed = 1)

# Difficulty = entropy of the class probabilities behind each set.
p_test <- clf$predict_fun(res_aps$fitted_model, validate_x(z[idx_test, ]))
entropy <- -rowSums(p_test * log(p_test + 1e-12))
decile <- cut(entropy, breaks = quantile(entropy, seq(0, 1, 0.1)),
              include.lowest = TRUE,
              labels = paste0("D", 1:10))

sizes <- vapply(res_aps$sets, length, integer(1))
df3 <- data.frame(decile = decile, size = sizes)
df3_summary <- aggregate(size ~ decile, data = df3, FUN = mean)

p3 <- ggplot(df3_summary, aes(x = decile, y = size)) +
  geom_col(fill = ok_green, width = 0.6) +
  scale_y_continuous(limits = c(0, max(df3_summary$size) * 1.15),
                     expand = c(0, 0)) +
  labs(x = "Difficulty decile (low to high entropy)",
       y = "Mean prediction set size") +
  theme_wp(base_size = 10)

ggsave(file.path(fig_dir, "fig3_aps_sets.pdf"),
       p3, width = 5.5, height = 3.2, device = cairo_pdf)

keep("aps_coverage", coverage(res_aps, y_cls[idx_test]))
keep("aps_mean_size", mean(sizes))
keep("aps_size_easiest", df3_summary$size[1])
keep("aps_size_hardest", df3_summary$size[10])
print(df3_summary)

# -----------------------------------------------------------------------------
# Figure 4: Mondrian marginal vs group-conditional coverage.
# -----------------------------------------------------------------------------
draw_groups <- function(n) {
  x <- matrix(rnorm(n * 3), ncol = 3)
  group <- factor(ifelse(x[, 1] > 0, "high-noise", "low-noise"))
  # Standard deviation 3 against 0.75
  list(x = x, group = group,
       y = 1.5 * x[, 1] + rnorm(n, sd = ifelse(group == "high-noise", 3, 0.75)))
}
groups_once <- function(seed) {
  set.seed(seed)
  train <- draw_groups(1200)
  test <- draw_groups(400)
  split <- conformal_split(train$x, train$y, model = y ~ ., x_new = test$x,
                           alpha = 0.10, seed = seed)
  mond <- conformal_mondrian(train$x, train$y, model = y ~ ., x_new = test$x,
                             groups = train$group, groups_new = test$group,
                             alpha = 0.10, seed = seed)
  rbind(data.frame(method = "split", coverage_by_group(split, test$y, test$group)),
        data.frame(method = "mondrian", coverage_by_group(mond, test$y, test$group)))
}
df4 <- do.call(rbind, lapply(seq_len(reps), groups_once))
df4 <- aggregate(coverage ~ method + group, data = df4, FUN = mean)
for (i in seq_len(nrow(df4))) {
  keep(sprintf("mondrian_%s_%s", df4$method[i], sub("-noise", "", df4$group[i])), df4$coverage[i])
}
df4$method <- factor(c(split = "Split conformal", mondrian = "Mondrian")[df4$method],
                     levels = c("Split conformal", "Mondrian"))

p4 <- ggplot(df4, aes(x = group, y = coverage, fill = method)) +
  geom_hline(yintercept = 0.90, linewidth = 0.35,
             colour = "grey50", linetype = "dashed") +
  geom_col(position = position_dodge(width = 0.7), width = 0.6) +
  geom_text(aes(label = sprintf("%.2f", coverage)),
            position = position_dodge(width = 0.7), vjust = 1.8,
            size = 3.1, family = fam, colour = "white") +
  scale_fill_manual(values = c(ok_red, ok_blue)) +
  scale_y_continuous(limits = c(0, 1.02), expand = c(0, 0), breaks = seq(0, 1, 0.25)) +
  labs(x = NULL, y = "Mean empirical coverage") +
  guides(fill = guide_legend(nrow = 1)) +
  theme_wp(base_size = 10)

ggsave(file.path(fig_dir, "fig4_mondrian.pdf"),
       p4, width = 5.5, height = 3.2, device = cairo_pdf)

# -----------------------------------------------------------------------------
# Figure 5: weighted conformal under covariate shift.
# -----------------------------------------------------------------------------
draw_shift <- function(n, mean) {
  x <- matrix(rnorm(n, mean = mean), ncol = 1)
  list(x = x, y = 1.5 * x[, 1] + rnorm(n, sd = 0.5 + 0.3 * abs(x[, 1])))
}
ratio <- function(x) dnorm(x[, 1], mean = 1.5) / dnorm(x[, 1])
shift_once <- function(seed) {
  set.seed(seed)
  train <- draw_shift(600, 0)
  test <- draw_shift(400, 1.5)
  split <- conformal_split(train$x, train$y, model = y ~ ., x_new = test$x,
                           alpha = 0.10, seed = seed)
  # The test-point weights give the exact procedure of Tibshirani et al. (2019),
  # in which each test point receives its own conformal quantile.
  weighted <- conformal_weighted(train$x, train$y, model = y ~ ., x_new = test$x,
                                 weights = ratio(train$x), weights_new = ratio(test$x),
                                 alpha = 0.10, seed = seed)
  w <- interval_width(weighted)
  data.frame(split_coverage = coverage(split, test$y),
             weighted_coverage = coverage(weighted, test$y),
             split_width = median(interval_width(split)),
             weighted_width = median(w), unbounded = mean(is.infinite(w)))
}
shift <- colMeans(do.call(rbind, lapply(seq_len(reps), shift_once)))
for (s in names(shift)) keep(paste0("shift_", s), shift[[s]])

df5 <- data.frame(method = c("Split conformal", "Weighted conformal"),
                  coverage = shift[c("split_coverage", "weighted_coverage")])
p6 <- ggplot(df5, aes(x = method, y = coverage, fill = method)) +
  geom_hline(yintercept = 0.90, linewidth = 0.35,
             colour = "grey50", linetype = "dashed") +
  geom_col(width = 0.5) +
  geom_text(aes(label = sprintf("%.2f", coverage)),
            vjust = 1.8, size = 3.1, family = fam, colour = "white") +
  scale_fill_manual(values = c(ok_red, ok_blue)) +
  scale_y_continuous(limits = c(0, 1), expand = c(0, 0)) +
  labs(x = NULL, y = "Mean coverage on shifted test sets") +
  guides(fill = "none") +
  theme_wp(base_size = 10)

ggsave(file.path(fig_dir, "fig5_weighted.pdf"),
       p6, width = 5.5, height = 3.0, device = cairo_pdf)

# -----------------------------------------------------------------------------
# Figure 6: COMPAS fairness case study (real data).
# -----------------------------------------------------------------------------
# The file has one row per person, so it is read from ProPublica and not kept here.
compas <- read.csv(
  "https://raw.githubusercontent.com/propublica/compas-analysis/master/compas-scores-two-years.csv",
  stringsAsFactors = FALSE
)[c("days_b_screening_arrest", "is_recid", "c_charge_degree", "score_text",
    "race", "sex", "age", "priors_count", "juv_fel_count", "juv_misd_count",
    "two_year_recid")]
keep("compas_file", nrow(compas))
# ProPublica's standard screening.
compas <- subset(compas, days_b_screening_arrest <= 30 & days_b_screening_arrest >= -30 &
                   is_recid != -1 & c_charge_degree != "O" & score_text != "N/A")
keep("compas_screened", nrow(compas))
compas <- compas[compas$race %in% c("African-American", "Caucasian"), ]
keep("compas_used", nrow(compas))
compas$race <- factor(compas$race,
                      levels = c("Caucasian", "African-American"))
compas$outcome <- factor(as.character(compas$two_year_recid),
                          levels = c("0", "1"),
                          labels = c("No recid", "Recid"))

# Encode features as a numeric matrix (predictset requires numeric x).
make_xmat <- function(df) {
  mm <- model.matrix(~ age + sex + priors_count + juv_fel_count +
                       juv_misd_count + c_charge_degree, data = df)
  mm[, -1, drop = FALSE]  # drop intercept
}

glm_pipeline <- make_model(
  train_fun = function(x, y) {
    glm(y ~ ., data = cbind(data.frame(y = y), as.data.frame(x)),
        family = "binomial")
  },
  predict_fun = function(object, x_new) {
    p <- predict(object, newdata = as.data.frame(x_new),
                 type = "response")
    cbind(`No recid` = 1 - p, `Recid` = p)
  },
  type = "classification"
)

# Half of the defendants to train and calibrate, half to test, 200 times over.
# Both methods use the same score (LAC), so the only difference is the groups.
x_all <- make_xmat(compas)
compas_once <- function(seed) {
  set.seed(seed)
  test <- sample(nrow(compas), floor(nrow(compas) / 2))
  y <- compas$outcome
  race <- compas$race
  pooled <- conformal_lac(x_all[-test, ], y[-test], model = glm_pipeline,
                          x_new = x_all[test, ], alpha = 0.10, seed = seed)
  mond <- conformal_mondrian_class(x_all[-test, ], y[-test], model = glm_pipeline,
                                   x_new = x_all[test, ], alpha = 0.10, seed = seed,
                                   groups = race[-test], groups_new = race[test])
  size <- function(r) tapply(set_size(r), race[test], mean)
  one <- function(r, method) {
    out <- coverage_by_group(r, y[test], race[test])
    data.frame(method = method, group = out$group, coverage = out$coverage,
               size = as.numeric(size(r)[out$group]))
  }
  rbind(one(pooled, "pooled"), one(mond, "mondrian"))
}
df6 <- do.call(rbind, lapply(seq_len(reps), compas_once))
df6 <- aggregate(cbind(coverage, size) ~ method + group, data = df6, FUN = mean)
for (i in seq_len(nrow(df6))) {
  short <- sprintf("compas_%s_%s", df6$method[i], c("Caucasian" = "white", "African-American" = "black")[df6$group[i]])
  keep(paste0(short, "_coverage"), df6$coverage[i])
  keep(paste0(short, "_size"), df6$size[i])
}
df6$group <- factor(df6$group, levels = c("Caucasian", "African-American"))
df6$method <- factor(c(pooled = "One quantile for everyone", mondrian = "Mondrian: one per group")[df6$method],
                     levels = c("One quantile for everyone", "Mondrian: one per group"))

p6 <- ggplot(df6, aes(x = group, y = coverage, fill = method)) +
  geom_hline(yintercept = 0.90, linewidth = 0.35,
             colour = "grey50", linetype = "dashed") +
  geom_col(position = position_dodge(width = 0.7), width = 0.55) +
  geom_text(aes(label = sprintf("%.3f", coverage)),
            position = position_dodge(width = 0.7), vjust = 1.8,
            size = 3.1, family = fam, colour = "white") +
  scale_fill_manual(values = c(ok_red, ok_blue)) +
  scale_y_continuous(limits = c(0, 1), expand = c(0, 0)) +
  labs(x = NULL, y = "Mean empirical coverage") +
  guides(fill = guide_legend(nrow = 1)) +
  theme_wp(base_size = 10)

ggsave(file.path(fig_dir, "fig6_compas.pdf"),
       p6, width = 5.5, height = 3.2, device = cairo_pdf)

dir.create("paper/rj_submit/data", showWarnings = FALSE)
write.csv(results, "paper/rj_submit/data/results.csv", row.names = FALSE)
# The version the paper describes
writeLines(as.character(packageVersion("predictset")), "paper/rj_submit/data/version.txt")
