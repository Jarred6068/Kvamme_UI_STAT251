#Checks the numbers on the Week 16 Lecture 36 deck (12/07/2026): an introduction to one-way ANOVA. Why running a
#t-test for every pair of groups inflates the chance of a Type I error (the multiple comparisons problem), the
#familywise error rate 1 - (1 - alpha)^m for m = k(k - 1)/2 independent tests, the Bonferroni fix alpha/m, and the
#idea behind ANOVA: between-group variation (signal) against within-group variation (noise).
#It draws:
#
#  l36_bills.png              Palmer penguins: bill length by species, every bird plus a bar at each species mean
#  l36_fwer.png               P(at least one Type I error) against the number of groups k, all pairs tested at 0.05
#  l36_signal_noise.png       the same three group means with small and with large within-group spread (simulated)
#  l36_which.png              practice: means far apart with lots of noise (A) vs means close with little noise (B)
#  l36_figure_sizes.csv       the size, in points, each figure is drawn at
#
#The same numbers are asserted on the Week 16 notes page (lecturemenu16.Rmd, setup chunk).
#
#DATA
#  assets/penguins_palmer.csv: Palmer penguins (Gorman, Williams & Fraser 2014, PLoS ONE 9(3): e90081; the
#  palmerpenguins R package), 344 birds measured 2007-2009 at Palmer Station, Antarctica. Two birds have no
#  measurements, which leaves 342 bill lengths: Adelie 151, Chinstrap 68, Gentoo 123.
#  The signal/noise and practice panels and the five-section simulation are simulated (seeded below).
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

#---- Palmer penguins: bill length by species
pg <- read.csv(file.path(assets_dir, 'penguins_palmer.csv'))
pg <- pg[!is.na(pg$bill_length_mm), ]
n_i <- table(pg$species); m_i <- tapply(pg$bill_length_mm, pg$species, mean); s_i <- tapply(pg$bill_length_mm, pg$species, sd)
stopifnot(nrow(pg) == 342, identical(as.vector(n_i), c(151L, 68L, 123L)),
          identical(as.vector(round(m_i, 2)), c(38.79, 48.83, 47.50)),
          identical(as.vector(round(s_i, 2)), c(2.66, 3.34, 3.08)),
          identical(pg$bill_length_mm[1:5], c(39.1, 39.5, 40.3, 36.7, 39.3)),
          identical(pg$island[1:5], rep('Torgersen', 5)), identical(range(pg$year), c(2007L, 2009L)))

#---- the familywise error rate: m = k(k - 1)/2 pairs, each tested at alpha = 0.05
fw <- function(m, a = 0.05) 1 - (1 - a)^m
stopifnot(choose(3, 2) == 3, choose(5, 2) == 10, choose(7, 2) == 21,
          round(0.95^3, 3) == 0.857, round(fw(3), 3) == 0.143,
          round(0.95^10, 3) == 0.599, round(fw(10), 3) == 0.401,
          round(fw(6), 3) == 0.265, round(fw(15), 3) == 0.537, round(fw(21), 3) == 0.659, round(fw(28), 3) == 0.762,
          #Bonferroni: 10 tests at 0.05/10 = 0.005 each keeps the familywise rate at or below 0.05
          0.05 / 10 == 0.005, fw(10, 0.005) <= 0.05, round(fw(10, 0.005), 4) == 0.0489,
          #three tests at 0.05/3
          round(0.05 / 3, 4) == 0.0167)

#---- simulation: five sections of 20 students, all from the same population (H0 true), every pair t-tested
set.seed(2026)
sim_hit <- replicate(10000, {
  y <- rnorm(100, 75, 10)
  p <- pairwise.t.test(y, rep(1:5, each = 20), p.adjust.method = 'none', pool.sd = FALSE)$p.value
  any(p < 0.05, na.rm = TRUE)
})
stopifnot(round(mean(sim_hit), 3) == 0.287)

#---- type size helpers: points in, refuse anything under 16pt
MIN_PT <- 16
tsz <- function(pt) { stopifnot(pt >= MIN_PT); pt / .pt }
el <- function(pt, ...) { stopifnot(pt >= MIN_PT); element_text(size = pt, ...) }
NAVY <- "#1F3864"; SHADE <- "#8FAADC"; RED <- "#C00000"
sc <- theme_bw() + theme(axis.text = el(16, colour = 'black'), axis.title = el(16), plot.title = el(18, face = 'bold'),
                         strip.text = el(18, face = 'bold'), strip.background = element_rect(fill = 'grey92'),
                         panel.grid.minor = element_blank(), plot.margin = margin(6, 14, 4, 6))
sizes <- data.frame(file = character(), width_pt = numeric(), height_pt = numeric())
save_fig <- function(g, file, wpt, hpt) {
  ggsave(file.path(assets_dir, file), g, width = wpt / 72, height = hpt / 72, dpi = 200, bg = 'white')
  sizes[nrow(sizes) + 1, ] <<- list(file, wpt, hpt)
}
dots <- function(...) geom_jitter(width = 0.16, height = 0, size = 2.6, shape = 21, colour = NAVY, fill = SHADE,
                                  stroke = 0.6, alpha = 0.85, ...)
meanbar <- function() stat_summary(fun = mean, geom = 'crossbar', width = 0.55, colour = RED, linewidth = 0.9)

#---- l36_bills.png
set.seed(7)
gb <- ggplot(pg, aes(species, bill_length_mm)) + dots() + meanbar() +
  scale_x_discrete(labels = c(Adelie = 'Adélie', Chinstrap = 'Chinstrap', Gentoo = 'Gentoo')) +
  labs(x = NULL, y = 'Bill length (mm)') + sc + coord_flip()
save_fig(gb, 'l36_bills.png', 760, 250)

#---- l36_fwer.png
fd <- data.frame(k = 2:8); fd$m <- choose(fd$k, 2); fd$p <- fw(fd$m)
gf <- ggplot(fd, aes(k, p)) +
  geom_hline(yintercept = 0.05, colour = RED, linewidth = 1, linetype = 'dashed') +
  geom_line(colour = NAVY, linewidth = 1) +
  geom_point(size = 4, shape = 21, colour = NAVY, fill = SHADE, stroke = 1) +
  geom_text(aes(label = sprintf('%.2f', p)), vjust = -1, size = tsz(16)) +
  annotate('text', x = 8, y = 0.05, label = 'alpha == 0.05', parse = TRUE, colour = RED, vjust = -0.6, hjust = 1,
           size = tsz(16)) +
  scale_x_continuous(breaks = 2:8) + scale_y_continuous(limits = c(0, 0.92), breaks = seq(0, 0.8, 0.2)) +
  labs(x = 'Number of groups, k', y = 'P(at least one\nType I error)') + sc
save_fig(gf, 'l36_fwer.png', 640, 300)

#---- l36_signal_noise.png: identical group means, small vs large spread (each group re-centred on its mean)
mk <- function(mu, sd, n, lbl) {
  y <- unlist(lapply(mu, function(m) { e <- rnorm(n, 0, sd); m + e - mean(e) }))
  data.frame(group = rep(names(mu), each = n), y = y, panel = lbl)
}
set.seed(123)
mu3 <- c(A = 9, B = 13, C = 11)
sn <- rbind(mk(mu3, 0.8, 12, 'Little noise'), mk(mu3, 3.5, 12, 'Lots of noise'))
sn$panel <- factor(sn$panel, levels = c('Little noise', 'Lots of noise'))
stopifnot(all(abs(tapply(sn$y, list(sn$panel, sn$group), mean) - rep(mu3, each = 2)) < 1e-9))
gs <- ggplot(sn, aes(group, y)) + dots() + meanbar() + facet_wrap(~panel) +
  labs(x = 'Group', y = 'Response') + sc
save_fig(gs, 'l36_signal_noise.png', 760, 280)

#---- l36_which.png: A = means 8 apart with sd 5; B = means 2 apart with sd 0.5
set.seed(31)
wh <- rbind(mk(c(A1 = 10, A2 = 14, A3 = 18), 5, 12, 'Study A'), mk(c(B1 = 11, B2 = 12, B3 = 13), 0.5, 12, 'Study B'))
wh$group <- sub('^[AB]', 'Group ', wh$group)
Fstat <- function(d) summary(aov(y ~ group, data = d))[[1]][1, 'F value']
FA <- Fstat(subset(wh, panel == 'Study A')); FB <- Fstat(subset(wh, panel == 'Study B'))
stopifnot(FB > 5 * FA)
gw <- ggplot(wh, aes(group, y)) + dots() + meanbar() + facet_wrap(~panel) +
  labs(x = NULL, y = 'Response') + sc
save_fig(gw, 'l36_which.png', 680, 220)

write.csv(sizes, file.path(assets_dir, 'l36_figure_sizes.csv'), row.names = FALSE)
print(sizes)
message(sprintf('F for study A = %.1f, study B = %.1f; simulation familywise rate = %.3f', FA, FB, mean(sim_hit)))

#---- the lecture's data set, saved next to the deck (lecture_slides/Week 16/2026/) for download
lec_dir <- file.path(dirname(assets_dir), 'lecture_slides', 'Week 16', '2026')
dir.create(lec_dir, recursive = TRUE, showWarnings = FALSE)
write.csv(data.frame(species = pg$species, island = pg$island, year = pg$year, bill_length_mm = pg$bill_length_mm),
          file.path(lec_dir, 'palmer_penguins_bill_length.csv'), row.names = FALSE)
