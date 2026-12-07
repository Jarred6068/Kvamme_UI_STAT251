#Checks the numbers on the Week 15 Lecture 34 deck (12/02/2026): the coefficient of determination
#r^2 = SSR / SST = 1 - SSE / SST, and the t-test and confidence interval for the slope,
#t_obs = (beta-hat - 0) / SE(beta-hat) ~ t(n - 2), SE(beta-hat) = s / (s_x sqrt(n - 1)), s = sqrt(SSE / (n - 2)).
#It draws:
#
#  l34_two_predictions.png  the exam data predicted two ways: every student gets y-bar (misses add to SST) versus
#                           the least-squares line (misses add to SSE)
#  l34_luck.png             four simulated samples of 11 students from a population where the third exam says nothing
#                           about the final (beta = 0); each sample's fitted line still has a nonzero slope
#  l34_model.png            the regression model: normal curves of y with the same spread, centred on the line
#  l34_t_pvalue.png         the t(9) distribution with both tails beyond |t_obs| = 2.66 shaded (P-value = 0.026)
#  l34_figure_sizes.csv     the size, in points, each figure is drawn at
#
#The slides carried from Lecture 33 reuse l33_exam_blank.png, l33_residuals.png and l33_extrap.png.
#The same numbers are asserted on the Week 15 notes page (lecturemenu15.Rmd, setup chunk).
#
#DATA
#  OpenStax Introductory Statistics 2e, Example 12.6: third exam (out of 80) and final exam (out of 200) for 11
#  statistics students. The book's LinRegTTest output (Figure 12.14, p. 629) gives t = 2.657560155, p = .0261501512,
#  df = 9, s = 16.41237711, r^2 = .4396931104; the stopifnot() calls below match all of them.
#  docs/Data/NL_team_statistics.csv: the 16 National League teams, 2010 (r = 0.62 runs vs wins, -0.85 ERA vs wins).
#
#TYPE SIZE. Same rule as the other make_lectureN_figures.R scripts: nothing on a slide is under 16pt.

library(ggplot2)

this_file <- tryCatch(normalizePath(sys.frame(1)$ofile, winslash = "/"),
                      error = function(e) NA_character_)
if (is.na(this_file)) {
  args <- commandArgs(trailingOnly = FALSE)
  m <- grep("^--file=", args, value = TRUE)
  this_file <- if (length(m)) normalizePath(sub("^--file=", "", m[[1]]),
                                            winslash = "/") else NA_character_
}
if (is.na(this_file)) stop("Could not determine the script location; run it with Rscript.")
assets_dir <- dirname(this_file)

#---- third exam / final exam (Example 12.6)
x3 <- c(65, 67, 71, 71, 66, 75, 67, 70, 71, 69, 69)
yF <- c(175, 133, 185, 163, 126, 198, 153, 163, 159, 151, 159)
fx <- lm(yF ~ x3); sx <- summary(fx)
SST <- sum((yF - mean(yF))^2); SSE <- sum(resid(fx)^2); SSR <- sum((fitted(fx) - mean(yF))^2)
stopifnot(round(SST, 1) == 4326.7, round(SSE, 1) == 2424.3, round(SSR, 1) == 1902.4, all.equal(SST, SSE + SSR),
          #r^2 three ways, from the rounded slide numbers too
          round(4326.7 - 2424.3, 1) == 1902.4, round(1902.4 / 4326.7, 2) == 0.44, round(1 - 2424.3 / 4326.7, 2) == 0.44,
          round(0.6631^2, 4) == 0.4397, round(sx$r.squared, 4) == 0.4397,
          #the book's calculator output (Figure 12.14)
          round(sx$sigma, 4) == 16.4124, round(sx$coefficients[2, 3], 4) == 2.6576, round(sx$coefficients[2, 4], 4) == 0.0262,
          #the slope test by hand, from the rounded slide numbers
          round(sqrt(2424.3 / 9), 2) == 16.41, round(2.857 * sqrt(10), 3) == 9.035, round(16.41 / (2.857 * sqrt(10)), 3) == 1.816,
          round(sx$coefficients[2, 2], 3) == 1.816, round(4.83 / 1.816, 2) == 2.66,
          #the t-table row for df = 9: two-tail 0.05 and 0.01 columns
          round(qt(0.975, 9), 3) == 2.262, round(qt(0.995, 9), 3) == 3.250, 2.262 < 2.66, 2.66 < 3.250,
          round(pt(-2.66, 9), 3) == 0.013,
          #the 95% confidence interval for beta
          round(2.262 * 1.816, 2) == 4.11, round(4.83 - 4.11, 2) == 0.72, round(4.83 + 4.11, 2) == 8.94,
          identical(round(unname(confint(fx)[2, ]), 2), c(0.72, 8.94)))

#---- 2010 National League: r^2 for runs and for ERA
nl <- read.csv(file.path(dirname(assets_dir), 'Data', 'NL_team_statistics.csv'))
stopifnot(round(cor(nl$Runs, nl$W), 2) == 0.62, round(cor(nl$ERA, nl$W), 2) == -0.85,
          round(0.62^2, 2) == 0.38, round((-0.85)^2, 2) == 0.72)

#---- type size helpers: points in, refuse anything under 16pt
MIN_PT <- 16
tsz <- function(pt) { stopifnot(pt >= MIN_PT); pt / .pt }
el <- function(pt, ...) { stopifnot(pt >= MIN_PT); element_text(size = pt, ...) }
NAVY <- "#1F3864"; SHADE <- "#8FAADC"; RED <- "#C00000"
pts <- function(...) geom_point(size = 3.4, shape = 21, colour = NAVY, fill = SHADE, stroke = 0.9, ...)
sc <- theme_bw() + theme(axis.text = el(16, colour = 'black'), axis.title = el(16), plot.title = el(18, face = 'bold'),
                         panel.grid.minor = element_blank(), plot.margin = margin(6, 14, 4, 6))
sizes <- data.frame(file = character(), width_pt = numeric(), height_pt = numeric())
save_fig <- function(g, file, wpt, hpt) {
  ggsave(file.path(assets_dir, file), g, width = wpt / 72, height = hpt / 72, dpi = 200, bg = 'white')
  sizes[nrow(sizes) + 1, ] <<- list(file, wpt, hpt)
}
lab <- function(x, y, s, col, hj = 0.5, pt = 16, parse = FALSE)
  annotate('label', x = x, y = y, label = s, colour = col, hjust = hj, size = tsz(pt), fontface = 'bold', parse = parse,
           fill = 'white', border.colour = NA, label.padding = unit(0.12, 'lines'))

#---- predicting the exam data two ways
ed <- data.frame(x3, yF, fit = fitted(fx), ybar = mean(yF))
ex_axes <- list(scale_x_continuous(breaks = seq(64, 76, 4)), scale_y_continuous(breaks = seq(120, 200, 20)),
                coord_cartesian(xlim = c(64, 76), ylim = c(115, 205), expand = FALSE),
                labs(x = 'Third exam', y = 'Final exam'), sc)
gm <- ggplot(ed, aes(x3, yF)) +
  geom_hline(yintercept = mean(yF), colour = NAVY, linewidth = 1.1, linetype = 'dashed') +
  geom_segment(aes(xend = x3, yend = ybar), colour = RED, linewidth = 1.1) + pts() +
  lab(75.6, mean(yF) - 9, 'bar(y)==160.45', NAVY, 1, 16, parse = TRUE) +
  ggtitle('Predict the mean:  SST = 4326.7') + ex_axes
gl <- ggplot(ed, aes(x3, yF)) +
  geom_abline(intercept = coef(fx)[[1]], slope = coef(fx)[[2]], colour = NAVY, linewidth = 1.1) +
  geom_segment(aes(xend = x3, yend = fit), colour = RED, linewidth = 1.1) + pts() +
  ggtitle('Predict with the line:  SSE = 2424.3') + ex_axes
save_fig(gridExtra::arrangeGrob(gm, gl, nrow = 1), 'l34_two_predictions.png', 840, 290)

#---- could the slope be luck? four samples from a population with beta = 0 (simulated)
set.seed(3414)
luck <- do.call(rbind, lapply(1:4, function(k)
  data.frame(k = k, x = round(rnorm(11, 69.2, 2.86)), y = round(rnorm(11, 160.45, 16.41)))))
b_luck <- sapply(split(luck, luck$k), function(d) coef(lm(y ~ x, data = d))[[2]])
stopifnot(identical(unname(round(b_luck, 2)), c(-2.56, 1.49, 3.01, -1.45)))
lp <- lapply(1:4, function(k) {
  d <- luck[luck$k == k, ]; fk <- lm(y ~ x, data = d)
  ggplot(d, aes(x, y)) +
    geom_hline(yintercept = 160.45, colour = 'grey55', linewidth = 0.9, linetype = 'dashed') +
    geom_abline(intercept = coef(fk)[[1]], slope = coef(fk)[[2]], colour = NAVY, linewidth = 1.1) + pts() +
    ggtitle(bquote(hat(beta) == .(sprintf('%.2f', coef(fk)[[2]])))) +
    coord_cartesian(xlim = c(62, 77), ylim = c(115, 205), expand = FALSE) +
    theme_bw() + theme(axis.text = element_blank(), axis.ticks = element_blank(), axis.title = element_blank(),
                       panel.grid = element_blank(), plot.title = el(20, face = 'bold', hjust = 0.5),
                       plot.margin = margin(4, 6, 4, 6))
})
save_fig(gridExtra::arrangeGrob(grobs = lp, nrow = 1), 'l34_luck.png', 840, 230)
luck_slopes <- sprintf('%.2f', b_luck)

#---- the regression model: normal curves of y about the line, same spread at every x
a0 <- 2; b0 <- 0.6; sig <- 1; x0 <- c(2, 5, 8); k <- 2.2
curves <- do.call(rbind, lapply(x0, function(xx) {
  yy <- seq(-3.2, 3.2, length.out = 200) * sig + a0 + b0 * xx
  data.frame(g = xx, y = yy, x = xx + k * dnorm(yy, a0 + b0 * xx, sig))
}))
set.seed(34)
mpts <- data.frame(x = rep(x0, each = 7), y = a0 + b0 * rep(x0, each = 7) + rnorm(21, 0, sig))
gmod <- ggplot() +
  geom_vline(xintercept = x0, colour = 'grey60', linetype = 'dashed') +
  geom_abline(intercept = a0, slope = b0, colour = NAVY, linewidth = 1.2) +
  geom_path(data = curves, aes(x, y, group = g), colour = RED, linewidth = 1.1) +
  geom_point(data = mpts, aes(x, y), size = 3, shape = 21, colour = NAVY, fill = SHADE, stroke = 0.9) +
  lab(0.3, a0 + b0 * 0.3 + 1.5, 'mu[y]==alpha+beta*x', NAVY, 0, 18, parse = TRUE) +
  lab(x0[3] + 1.1, a0 + b0 * x0[3] - 2.3, 'same spread', RED, 0.5, 16) +
  lab(x0[3] + 1.1, a0 + b0 * x0[3] - 3.1, 'sigma[epsilon]~at~every~x', RED, 0.5, 16, parse = TRUE) +
  scale_x_continuous(breaks = x0, labels = c(expression(x[1]), expression(x[2]), expression(x[3]))) +
  coord_cartesian(xlim = c(0, 10.2), ylim = c(-0.5, 10.5), expand = FALSE) +
  labs(x = 'x', y = 'y') + sc + theme(axis.text.y = element_blank(), axis.ticks.y = element_blank(),
                                      panel.grid = element_blank())
save_fig(gmod, 'l34_model.png', 840, 290)

#---- the exam slope's P-value on t(9)
tt <- seq(-4.2, 4.2, length.out = 400); td <- data.frame(t = tt, d = dt(tt, 9))
gt <- ggplot(td, aes(t, d)) +
  geom_area(data = subset(td, t >= 2.66), fill = RED, alpha = 0.6) +
  geom_area(data = subset(td, t <= -2.66), fill = RED, alpha = 0.6) +
  geom_line(colour = NAVY, linewidth = 1.1) +
  geom_vline(xintercept = c(-2.66, 2.66), colour = RED, linewidth = 0.9) +
  lab(2.75, 0.30, 't[obs]==2.66', RED, 0, 18, parse = TRUE) + lab(-2.75, 0.30, '-2.66', RED, 1, 18) +
  lab(3.35, 0.07, '0.013', RED, 0.5, 16) + lab(-3.35, 0.07, '0.013', RED, 0.5, 16) +
  lab(0, 0.20, '"if"~H[0]~"is true:"~~t[obs]*"  ~  "*t(9)', NAVY, 0.5, 18, parse = TRUE) +
  scale_x_continuous(breaks = seq(-4, 4, 1)) + coord_cartesian(xlim = c(-4.2, 4.2), ylim = c(0, 0.42), expand = FALSE) +
  labs(x = 't', y = NULL) + sc + theme(axis.text.y = element_blank(), axis.ticks.y = element_blank(),
                                       panel.grid = element_blank())
save_fig(gt, 'l34_t_pvalue.png', 840, 260)

write.csv(sizes, file.path(assets_dir, 'l34_figure_sizes.csv'), row.names = FALSE)
print(sizes)
cat('simulated slopes in l34_luck.png:', luck_slopes, '\n')
