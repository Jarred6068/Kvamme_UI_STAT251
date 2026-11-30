#Checks the numbers on the Week 15 Lecture 33 deck (11/30/2026): covariance and the correlation coefficient
#r = s_xy / (s_x s_y), and the least-squares line y-hat = alpha-hat + beta-hat x with beta-hat = r s_y / s_x and
#alpha-hat = y-bar - beta-hat x-bar. It draws:
#
#  l33_cramer.png        two contingency tables, cells shaded by row percentage, each with its Cramer's V:
#                        speeding and cell phones (V = 0.03) and saliva vs swab COVID results (V = 0.80)
#  l33_levels.png        three simulated scatterplots: strong, moderate and no linear association
#  l33_quadrants.png     the moderate simulated data with lines at x-bar and y-bar; the sign of (x - x-bar)(y - y-bar)
#  l33_exam_blank.png    the third exam / final exam scatterplot with no line ("draw the best line")
#  l33_residuals.png     the same data with the least-squares line and each residual drawn as a red segment
#  l33_extrap.png        the vocabulary line extended down to age 1, where it predicts fewer than zero words
#  l33_figure_sizes.csv  the size, in points, each figure is drawn at
#
#The guess-the-correlation and cautions slides reuse l32_guess.png and l32_cautions.png from make_lecture32_figures.R.
#The same numbers are asserted on the Week 15 notes page (lecturemenu15.Rmd, setup chunk).
#
#DATA (all OpenStax Introductory Statistics 2e, Chapter 12, except the NL teams)
#  Example 12.5: vocabulary size of four children aged 3, 4, 6 and 7.
#  Example 12.6: third exam (out of 80) and final exam (out of 200) for 11 statistics students.
#  Section 12.3, "Residuals Plots": ice cream cones sold vs noon temperature on 9 random days.
#  Example 12.4: Svetlana's tutoring, y = 25 + 15x (an exact line, no data).
#  The two contingency tables are the Lecture 31/32 ones (checked in make_lecture31_figures.R and
#  make_lecture32_figures.R): OpenStax Example 3.20 (speeding and cell phones; the book calls it fictional) and
#  de Oliveira et al. (2021), J. Virol. Methods 296:114241, Table 1, protocol T (400 patients, saliva vs swab).
#  docs/Data/NL_team_statistics.csv: the 16 National League teams, 2010 (checked in make_lecture32_figures.R).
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

#---- vocabulary and age (Example 12.5): the hand computation on the slides
age <- c(3, 4, 6, 7); voc <- c(655, 1098, 2463, 3195)
dx <- age - mean(age); dy <- voc - mean(voc)
stopifnot(mean(age) == 5, mean(voc) == 1852.75,
          identical(dx * dy, c(2395.5, 754.75, 610.25, 2684.5)), sum(dx * dy) == 6445, sum(dx^2) == 10,
          round(cov(age, voc), 1) == 2148.3, round(sd(age), 3) == 1.826, round(sd(voc), 1) == 1180.2,
          round(2148.3 / (1.826 * 1180.2), 3) == 0.997, round(cor(age, voc), 4) == 0.9971,
          #the line: beta-hat = r s_y / s_x, from the rounded slide numbers too
          round(0.9971 * 1180.2 / 1.826, 1) == 644.5, coef(lm(voc ~ age))[[2]] == 644.5,
          coef(lm(voc ~ age))[[1]] == -1369.75, 1852.75 - 644.5 * 5 == -1369.75,
          -1369.75 + 644.5 * 5 == 1852.75, -1369.75 + 644.5 * 1 == -725.25)

#---- 2010 National League: runs vs wins
nl <- read.csv(file.path(dirname(assets_dir), 'Data', 'NL_team_statistics.csv'))
stopifnot(nrow(nl) == 16, round(cov(nl$Runs, nl$W), 1) == 392.7, round(sd(nl$Runs), 1) == 58.4,
          round(sd(nl$W), 1) == 10.8, round(392.7 / (58.4 * 10.8), 2) == 0.62, round(cor(nl$Runs, nl$W), 3) == 0.624,
          round(cov(nl$RPG, nl$W), 2) == 2.42, round(cor(nl$ERA, nl$W), 2) == -0.85, all.equal(cor(nl$RPG, nl$W), cor(nl$Runs, nl$W)))

#---- third exam / final exam (Example 12.6, Example 12.11)
x3 <- c(65, 67, 71, 71, 66, 75, 67, 70, 71, 69, 69)
yF <- c(175, 133, 185, 163, 126, 198, 153, 163, 159, 151, 159)
fx <- lm(yF ~ x3)
stopifnot(round(mean(x3), 2) == 69.18, round(sd(x3), 3) == 2.857, round(mean(yF), 2) == 160.45,
          round(sd(yF), 2) == 20.80, round(cor(x3, yF), 4) == 0.6631,
          round(coef(fx)[[2]], 2) == 4.83, round(coef(fx)[[1]], 2) == -173.51,
          #by hand from the rounded summaries: 4.828 and -173.6 (software, unrounded: -173.51)
          round(0.6631 * 20.80 / 2.857, 3) == 4.828, round(160.45 - 4.828 * 69.18, 1) == -173.6,
          #the book's predictions use the rounded line -173.51 + 4.83x
          round(-173.51 + 4.83 * 73, 2) == 179.08, round(-173.51 + 4.83 * 66, 2) == 145.27,
          round(126 - (-173.51 + 4.83 * 66), 2) == -19.27,
          min(x3) == 65, max(x3) == 75)
sse_exam <- sum(resid(fx)^2)
stopifnot(round(sse_exam, 1) == 2424.3)

#---- ice cream cones vs noon temperature (Section 12.3, Table 12.5)
tF <- c(70, 85, 65, 72, 80, 61, 75, 78, 68); cones <- c(105, 240, 49, 147, 231, 38, 193, 196, 89)
fi <- lm(cones ~ tF)
stopifnot(round(coef(fi)[[1]], 2) == -567.48, round(coef(fi)[[2]], 2) == 9.78, round(cor(tF, cones), 3) == 0.975,
          round(-567.48 + 9.78 * 75, 1) == 166.0, round(193 - (-567.48 + 9.78 * 75), 1) == 27.0,
          min(tF) == 61, max(tF) == 85)

#---- Cramer's V for the two tables on the opening slide
cramer <- function(M) unname(sqrt(chisq.test(M, correct = FALSE)$statistic / (sum(M) * (min(dim(M)) - 1))))
SP <- matrix(c(25, 280, 45, 405), 2, byrow = TRUE)        # rows: cell phone user yes / no; cols: violation yes / no
SW <- matrix(c(119, 5, 33, 243), 2, byrow = TRUE)         # rows: saliva + / -; cols: swab + / -
stopifnot(round(cramer(SP), 2) == 0.03, round(cramer(SW), 2) == 0.80,
          round(unname(chisq.test(SW, correct = FALSE)$statistic), 1) == 256.3,
          identical(round(100 * SP[, 1] / rowSums(SP)), c(8, 10)), identical(round(100 * SW[, 1] / rowSums(SW)), c(96, 12)))

#---- Svetlana (Example 12.4)
stopifnot(25 + 15 * 3 == 70)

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

#---- two contingency tables, each cell shaded by its row percentage
tab_df <- function(M, rows, cols) {
  d <- expand.grid(r = seq_len(nrow(M)), c = seq_len(ncol(M)))
  d$n <- M[cbind(d$r, d$c)]; d$pct <- 100 * d$n / rowSums(M)[d$r]
  d$row <- factor(rows[d$r], levels = rev(rows)); d$col <- factor(cols[d$c], levels = cols)
  d$txt <- sprintf('%d
(%.0f%%)', d$n, d$pct); d
}
tab_plot <- function(d, title, xlab, ylab)
  ggplot(d, aes(col, row)) + geom_tile(aes(fill = pct), colour = 'white', linewidth = 2) +
  geom_text(aes(label = txt, colour = pct > 55), size = tsz(18), fontface = 'bold', lineheight = 0.9) +
  scale_fill_gradient(low = '#F2F2F2', high = NAVY, limits = c(0, 100), guide = 'none') +
  scale_colour_manual(values = c(`FALSE` = 'black', `TRUE` = 'white'), guide = 'none') +
  scale_x_discrete(position = 'top') + labs(title = title, x = xlab, y = ylab) +
  theme_minimal() + theme(axis.text = el(16, colour = 'black'), axis.title = el(16), panel.grid = element_blank(),
                          plot.title = el(18, face = 'bold', hjust = 0.5), plot.margin = margin(4, 10, 4, 6))
c1 <- tab_plot(tab_df(SP, c('Yes', 'No'), c('Violation', 'None')), 'Speeding and cell phones:  V = 0.03',
               'Speeding violation (row %)', 'Cell phone user')
c2 <- tab_plot(tab_df(SW, c('Positive', 'Negative'), c('Positive', 'Negative')), 'Saliva and swab tests:  V = 0.80',
               'Swab test (row %)', 'Saliva test')
save_fig(gridExtra::arrangeGrob(c1, c2, nrow = 1), 'l33_cramer.png', 840, 250)

#---- three levels of linear association (simulated)
set.seed(33)
n0 <- 40; u <- runif(n0, 0, 10)
lev <- list(Strong = data.frame(x = u, y = 2 + 0.9 * u + rnorm(n0, 0, 0.8)),
            Moderate = data.frame(x = u, y = 3 + 0.5 * u + rnorm(n0, 0, 1.5)),
            None = data.frame(x = u, y = rnorm(n0, 5, 1.6)))
r_lev <- sapply(lev, function(d) cor(d$x, d$y))
stopifnot(identical(unname(round(r_lev, 2)), c(0.96, 0.58, 0.06)))
blank <- theme_bw() + theme(axis.text = element_blank(), axis.ticks = element_blank(), axis.title = element_blank(),
                            panel.grid = element_blank(), plot.title = el(20, face = 'bold', hjust = 0.5),
                            plot.margin = margin(4, 6, 4, 6))
lp <- lapply(names(lev), function(k) ggplot(lev[[k]], aes(x, y)) + pts() + ggtitle(k) + blank)
save_fig(gridExtra::arrangeGrob(grobs = lp, nrow = 1), 'l33_levels.png', 840, 250)

#---- covariance: the four quadrants around (x-bar, y-bar), on the moderate data
qd <- lev$Moderate; mx <- mean(qd$x); my <- mean(qd$y)
qd$sgn <- ifelse((qd$x - mx) * (qd$y - my) > 0, 'pos', 'neg')
xr <- range(qd$x) + c(-0.6, 0.6); yr <- range(qd$y) + c(-1.2, 1.2)
gq <- ggplot(qd, aes(x, y)) +
  annotate('rect', xmin = mx, xmax = xr[2], ymin = my, ymax = yr[2], fill = SHADE, alpha = 0.3) +
  annotate('rect', xmin = xr[1], xmax = mx, ymin = yr[1], ymax = my, fill = SHADE, alpha = 0.3) +
  geom_vline(xintercept = mx, linetype = 'dashed', colour = NAVY, linewidth = 0.8) +
  geom_hline(yintercept = my, linetype = 'dashed', colour = NAVY, linewidth = 0.8) +
  geom_point(aes(fill = sgn), size = 3.4, shape = 21, colour = NAVY, stroke = 0.9) +
  scale_fill_manual(values = c(pos = SHADE, neg = RED), guide = 'none') +
  lab(xr[2] - 0.15, yr[2] - 0.5, '(+)(+) = +', NAVY, 1, 18) + lab(xr[1] + 0.15, yr[1] + 0.5, '(−)(−) = +', NAVY, 0, 18) +
  lab(xr[1] + 0.15, yr[2] - 0.5, '(−)(+) = −', RED, 0, 18) + lab(xr[2] - 0.15, yr[1] + 0.5, '(+)(−) = −', RED, 1, 18) +
  lab(mx + 0.1, yr[1] + 1.6, 'bar(x)', NAVY, 0, 18, parse = TRUE) + lab(xr[1] + 2.6, my + 0.5, 'bar(y)', NAVY, 0, 18, parse = TRUE) +
  coord_cartesian(xlim = xr, ylim = yr, expand = FALSE) +
  labs(x = 'x', y = 'y') + sc + theme(axis.text = element_blank(), axis.ticks = element_blank())
save_fig(gq, 'l33_quadrants.png', 840, 260)

#---- the exam data, no line, then with the least-squares line and residuals
ed <- data.frame(x3, yF, fit = fitted(fx))
ex_axes <- list(scale_x_continuous(breaks = seq(64, 76, 2)), scale_y_continuous(breaks = seq(120, 200, 20)),
                coord_cartesian(xlim = c(64, 76), ylim = c(115, 205), expand = FALSE),
                labs(x = 'Third exam score (out of 80)', y = 'Final exam (out of 200)'), sc)
ge0 <- ggplot(ed, aes(x3, yF)) + pts() + ex_axes
save_fig(ge0, 'l33_exam_blank.png', 840, 290)

ge1 <- ggplot(ed, aes(x3, yF)) +
  geom_abline(intercept = coef(fx)[[1]], slope = coef(fx)[[2]], colour = NAVY, linewidth = 1.1) +
  geom_segment(aes(xend = x3, yend = fit), colour = RED, linewidth = 1.1) +
  pts() +
  lab(64.3, 198, 'hat(y)==-173.51+4.83*x', NAVY, 0, 18, parse = TRUE) +
  lab(65.25, 175, 'residual = 175 − 140.3 = 34.7', RED, 0, 16) +
  ex_axes
stopifnot(round(175 - (coef(fx)[[1]] + coef(fx)[[2]] * 65), 1) == 34.7, round(coef(fx)[[1]] + coef(fx)[[2]] * 65, 1) == 140.3)
save_fig(ge1, 'l33_residuals.png', 840, 290)

#---- extrapolating the vocabulary line to age 1
vd <- data.frame(age, voc)
gx <- ggplot(vd, aes(age, voc)) +
  annotate('rect', xmin = 3, xmax = 7, ymin = -1000, ymax = 3600, fill = SHADE, alpha = 0.2) +
  geom_hline(yintercept = 0, colour = 'grey40') +
  geom_abline(intercept = -1369.75, slope = 644.5, colour = NAVY, linewidth = 1.1) +
  pts() +
  annotate('point', x = 1, y = -725.25, shape = 4, size = 5, stroke = 2, colour = RED) +
  lab(1.15, -725.25, 'age 1:  −725 words?', RED, 0, 18) +
  lab(5, 3350, 'the data: ages 3 to 7', NAVY, 0.5, 16) +
  scale_x_continuous(breaks = 0:8) + scale_y_continuous(breaks = seq(-1000, 3500, 500)) +
  coord_cartesian(xlim = c(0, 8), ylim = c(-1000, 3600), expand = FALSE) +
  labs(x = 'Age (years)', y = 'Vocabulary (words)') + sc
save_fig(gx, 'l33_extrap.png', 840, 290)

write.csv(sizes, file.path(assets_dir, 'l33_figure_sizes.csv'), row.names = FALSE)
print(sizes)
