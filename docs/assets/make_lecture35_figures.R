#Checks the numbers on the Week 15 Lecture 35 deck (12/04/2026): testing for a linear association two ways,
#the Pearson correlation test, t_obs = r sqrt(n - 2) / sqrt(1 - r^2), and the slope test,
#t_obs = (beta-hat - 0) / SE(beta-hat), which give the same t_obs ~ t(n - 2) in simple linear regression;
#the 2010 National League practice (wins on team ERA: both tests, a confidence interval for the slope); and checking
#the conditions with a normal Q-Q plot and a residual plot on two data sets, one well behaved and one not.
#It draws:
#
#  l35_iris_qq.png            setosa irises, sepal width on sepal length: normal Q-Q plot of the residuals
#  l35_temps_qq.png           Central Park monthly temperature on month number: normal Q-Q plot of the residuals
#  l35_iris_resid.png         the iris line: residuals against fitted values
#  l35_temps_resid.png        the temperature line: residuals against month number (time order)
#  l35_figure_sizes.csv       the size, in points, each figure is drawn at
#
#The slides carried from Lecture 34 reuse its figures (l34_luck.png, l34_model.png, l34_t_pvalue.png).
#The same numbers are asserted on the Week 15 notes page (lecturemenu15.Rmd, setup chunk).
#
#DATA
#  OpenStax Introductory Statistics 2e, Example 12.6: third exam and final exam for 11 statistics students.
#  docs/Data/NL_team_statistics.csv: the 16 National League teams, 2010 (wins W and team ERA).
#  Fisher's iris data (R's built-in iris; Anderson 1935, Fisher 1936): the 50 Iris setosa flowers.
#  docs/Data/central_park_temps.csv: monthly mean temperature (F) in Central Park, New York (National Weather Service),
#  Jan 2008 - Dec 2017, 120 months with no missing values.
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
tcor <- function(r, n) r * sqrt(n - 2) / sqrt(1 - r^2)

#---- third exam / final exam (Example 12.6): the correlation test gives the slope test's t
x3 <- c(65, 67, 71, 71, 66, 75, 67, 70, 71, 69, 69)
yF <- c(175, 133, 185, 163, 126, 198, 153, 163, 159, 151, 159)
fx <- lm(yF ~ x3); sx <- summary(fx)
stopifnot(round(cor(x3, yF), 4) == 0.6631,
          #by hand, from the rounded slide numbers
          round(0.6631 * 3, 4) == 1.9893, round(sqrt(1 - 0.6631^2), 4) == 0.7485, round(1.9893 / 0.7485, 2) == 2.66,
          round(tcor(0.6631, 11), 2) == 2.66,
          #exactly the slope's t
          all.equal(tcor(cor(x3, yF), 11), sx$coefficients[2, 3]), round(sx$coefficients[2, 4], 3) == 0.026,
          #the largest residual: the student with 65 and 175
          round(max(resid(fx)), 1) == 34.7, x3[which.max(resid(fx))] == 65, yF[which.max(resid(fx))] == 175)

#---- 2010 National League: wins on ERA
nl <- read.csv(file.path(dirname(assets_dir), 'Data', 'NL_team_statistics.csv'))
fn <- lm(W ~ ERA, data = nl); sn <- summary(fn)
stopifnot(nrow(nl) == 16, round(cor(nl$ERA, nl$W), 3) == -0.850, round(coef(fn)[[2]], 2) == -19.15,
          round(coef(fn)[[1]], 2) == 157.45, round(sum(resid(fn)^2), 2) == 483.66, round(sd(nl$ERA), 4) == 0.4782,
          #the correlation test, from r = -0.850
          round(0.850 * sqrt(14), 3) == 3.180, round(sqrt(1 - 0.850^2), 4) == 0.5268, round(-3.180 / 0.5268, 2) == -6.04,
          all.equal(tcor(cor(nl$ERA, nl$W), 16), sn$coefficients[2, 3]),
          #the slope test, from the rounded slide numbers (equal to the above up to rounding)
          round(sqrt(483.66 / 14), 3) == 5.878, round(5.878 / (0.4782 * sqrt(15)), 3) == 3.174,
          round(sn$coefficients[2, 2], 3) == 3.174, round(-19.15 / 3.174, 2) == -6.03,
          #the t-table row for df = 14
          round(qt(0.975, 14), 3) == 2.145, round(qt(0.9995, 14), 3) == 4.140, sn$coefficients[2, 4] < 0.001,
          #the 95% confidence interval
          round(2.145 * 3.174, 2) == 6.81, round(-19.15 - 6.81, 2) == -25.96, round(-19.15 + 6.81, 2) == -12.34,
          identical(round(unname(confint(fn)[2, ]), 2), c(-25.96, -12.35)))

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
qq_pts <- function() stat_qq(size = 3.4, shape = 21, colour = NAVY, fill = SHADE, stroke = 0.9)
qq_line <- function() stat_qq_line(colour = NAVY, linewidth = 1)
bare <- theme(axis.text = element_blank(), axis.ticks = element_blank(), panel.grid = element_blank(),
              plot.title = el(20, face = 'bold', hjust = 0.5))

#---- Fisher's irises: sepal width on sepal length for the 50 setosa flowers (R's built-in iris data)
se <- subset(iris, Species == 'setosa'); fi <- lm(Sepal.Width ~ Sepal.Length, data = se)
stopifnot(nrow(se) == 50, round(cor(se$Sepal.Length, se$Sepal.Width), 2) == 0.74,
          round(coef(fi)[[1]], 2) == -0.57, round(coef(fi)[[2]], 2) == 0.80,
          identical(se$Sepal.Length[1:5], c(5.1, 4.9, 4.7, 4.6, 5.0)), identical(se$Sepal.Width[1:5], c(3.5, 3.0, 3.2, 3.1, 3.6)))

#---- Central Park monthly mean temperature, Jan 2008 - Dec 2017, on month number (time order)
cp <- read.csv(file.path(dirname(assets_dir), 'Data', 'central_park_temps.csv'))
cp <- subset(cp, YEAR >= 2008 & YEAR <= 2017)
tp <- data.frame(m = 1:120, temp = as.vector(t(as.matrix(cp[, 2:13]))))
ft <- lm(temp ~ m, data = tp)
stopifnot(nrow(tp) == 120, !anyNA(tp$temp), identical(tp$temp[1:5], c(36.5, 35.8, 42.6, 54.9, 60.1)),
          round(coef(ft)[[1]], 2) == 54.42, round(coef(ft)[[2]], 3) == 0.025, summary(ft)$r.squared < 0.01)

#---- residual plot and normal Q-Q plot for a fitted line
qq_plot <- function(fit) ggplot(data.frame(r = resid(fit)), aes(sample = r)) + qq_line() + qq_pts() +
  labs(x = 'Normal quantile', y = 'Residual') + ggtitle('Normal Q-Q plot') + sc
resid_plot <- function(fit, xlab_fit) {
  d <- data.frame(f = fitted(fit), r = resid(fit))
  ggplot(d, aes(f, r)) + geom_hline(yintercept = 0, colour = 'grey45', linewidth = 0.9, linetype = 'dashed') +
    pts() + labs(x = xlab_fit, y = 'Residual') + ggtitle('Residual plot') + sc
}
save_fig(qq_plot(fi), 'l35_iris_qq.png', 520, 280)
save_fig(qq_plot(ft), 'l35_temps_qq.png', 520, 280)
save_fig(resid_plot(fi, 'Fitted sepal width (cm)'), 'l35_iris_resid.png', 520, 280)
#for the temperatures the fitted values are just time order, so plot the residuals against the month number
gtr <- ggplot(data.frame(m = tp$m, r = resid(ft)), aes(m, r)) +
  geom_hline(yintercept = 0, colour = 'grey45', linewidth = 0.9, linetype = 'dashed') +
  geom_line(colour = 'grey55', linewidth = 0.6) + pts() +
  scale_x_continuous(breaks = seq(0, 120, 12)) +
  labs(x = 'Month number (time order)', y = 'Residual') + ggtitle('Residual plot') + sc
save_fig(gtr, 'l35_temps_resid.png', 840, 240)

write.csv(sizes, file.path(assets_dir, 'l35_figure_sizes.csv'), row.names = FALSE)
print(sizes)

#---- the lecture's data sets, saved next to the deck (lecture_slides/Week 15/2026/) for download
lec_dir <- file.path(dirname(assets_dir), 'lecture_slides', 'Week 15', '2026')
write.csv(data.frame(team = nl$Team, ERA = nl$ERA, wins = nl$W),
          file.path(lec_dir, 'nl_2010_era_wins.csv'), row.names = FALSE)
write.csv(data.frame(flower = 1:50, sepal_length_cm = se$Sepal.Length, sepal_width_cm = se$Sepal.Width),
          file.path(lec_dir, 'iris_setosa_sepals.csv'), row.names = FALSE)
write.csv(data.frame(year = rep(2008:2017, each = 12), month = rep(month.abb, 10), month_number = tp$m,
                     mean_temp_F = tp$temp),
          file.path(lec_dir, 'central_park_monthly_temps_2008_2017.csv'), row.names = FALSE)
