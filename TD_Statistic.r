# Run install.packages() only once if not already installed
# install.packages("ggplot2")

library(datasets) # Built-in datasets (includes mtcars)
library(ggplot2)  # Optional: for extra publication-style graphs

# Inspect dataset structure and summary
data(mtcars)
str(mtcars)
summary(mtcars)








# =========================================================
# Complete R Script: mtcars Exercises 9(c), 18(a)-(e), & Extra Plots
# =========================================================

# 1. Install & load packages safely (installs to user library if missing)
user_lib <- Sys.getenv("R_LIBS_USER")
if (!dir.exists(user_lib)) {
  dir.create(user_lib, recursive = TRUE, showWarnings = FALSE)
}
if (nzchar(user_lib) && !(user_lib %in% .libPaths())) {
  .libPaths(c(user_lib, .libPaths()))
}

if (!requireNamespace("ggplot2", quietly = TRUE)) {
  install.packages("ggplot2", lib = user_lib, repos = "https://cloud.r-project.org")
}

library(datasets)
library(ggplot2)

data(mtcars)

# Save plots as PNG when running via Rscript (non-interactive); show in window if interactive
save_plots <- !interactive()

# ---------------------------------------------------------
# Exercise 9(c): Mean, Median, and SD of mpg by cyl using tapply()
# ---------------------------------------------------------
cat("\n--- Exercise 9(c): tapply() ---\n")
print(tapply(mtcars$mpg, mtcars$cyl, mean))
print(tapply(mtcars$mpg, mtcars$cyl, median))
print(tapply(mtcars$mpg, mtcars$cyl, sd))

# ---------------------------------------------------------
# (a) Bar chart of number of cars for each value of cyl
# ---------------------------------------------------------
if (save_plots) png("plot_18a_cyl_bar.png", width = 800, height = 600)
cyl_counts <- table(mtcars$cyl)
barplot(cyl_counts,
        main = "Number of Cars by Cylinder Count",
        xlab = "Number of Cylinders (cyl)",
        ylab = "Number of Cars",
        col = c("steelblue", "darkseagreen3", "coral"),
        ylim = c(0, max(cyl_counts) + 3))
if (save_plots) dev.off()

# ---------------------------------------------------------
# (b) Histogram of mpg
# ---------------------------------------------------------
if (save_plots) png("plot_18b_mpg_hist.png", width = 800, height = 600)
hist(mtcars$mpg,
     breaks = 8,
     main = "Histogram of Fuel Efficiency (mpg)",
     xlab = "Miles Per Gallon (mpg)",
     ylab = "Frequency",
     col = "lightblue",
     border = "white")
abline(v = mean(mtcars$mpg), col = "red", lwd = 2, lty = 2)
abline(v = median(mtcars$mpg), col = "darkblue", lwd = 2, lty = 3)
legend("topright",
       legend = c(paste("Mean:", round(mean(mtcars$mpg), 2)),
                  paste("Median:", round(median(mtcars$mpg), 2))),
       col = c("red", "darkblue"),
       lty = c(2, 3),
       lwd = 2)
if (save_plots) dev.off()

# ---------------------------------------------------------
# (c) Side-by-side box plots of mpg by cyl
# ---------------------------------------------------------
if (save_plots) png("plot_18c_mpg_boxplot.png", width = 800, height = 600)
boxplot(mpg ~ cyl, data = mtcars,
        main = "MPG by Number of Cylinders",
        xlab = "Number of Cylinders (cyl)",
        ylab = "Miles Per Gallon (mpg)",
        col = c("lightgreen", "khaki", "salmon"))
if (save_plots) dev.off()

# ---------------------------------------------------------
# (d) Scatter plot of mpg vs wt + trend line + correlation
# ---------------------------------------------------------
if (save_plots) png("plot_18d_mpg_wt_scatter.png", width = 800, height = 600)
plot(mtcars$wt, mtcars$mpg,
     main = "MPG vs. Car Weight",
     xlab = "Weight (1000 lbs)",
     ylab = "Miles Per Gallon (mpg)",
     pch = 19,
     col = "navy")
abline(lm(mpg ~ wt, data = mtcars), col = "red", lwd = 2)
if (save_plots) dev.off()

cat("\n--- Exercise 18(d): Correlation (wt vs mpg) ---\n")
print(cor(mtcars$wt, mtcars$mpg))

# ---------------------------------------------------------
# (e) Clustered bar chart & 100% stacked bar chart
# ---------------------------------------------------------
tab <- table(mtcars$am, mtcars$cyl)
cat("\n--- Exercise 18(e): Table (am vs cyl) ---\n")
print(tab)

if (save_plots) png("plot_18e_clustered.png", width = 800, height = 600)
barplot(tab,
        beside = TRUE,
        legend.text = c("Automatic", "Manual"),
        args.legend = list(x = "topright", bty = "n"),
        main = "Transmission by Cylinders (Counts)",
        xlab = "Number of Cylinders (cyl)",
        ylab = "Number of Cars",
        col = c("slateblue", "orange"),
        ylim = c(0, max(tab) + 4))
if (save_plots) dev.off()

prop_tab <- prop.table(tab, 2)
cat("\n--- Exercise 18(e): Column Proportions prop.table(tab, 2) ---\n")
print(round(prop_tab, 3))

if (save_plots) png("plot_18e_100_stacked.png", width = 800, height = 600)
barplot(prop_tab,
        beside = FALSE,
        legend.text = c("Automatic", "Manual"),
        args.legend = list(x = "topright", bg = "white"),
        main = "100% Stacked Bar Chart: Transmission by Cylinders",
        xlab = "Number of Cylinders (cyl)",
        ylab = "Proportion",
        col = c("slateblue", "orange"),
        ylim = c(0, 1.15))
if (save_plots) dev.off()

# ---------------------------------------------------------
# Additional Graphs (Base R + ggplot2)
# ---------------------------------------------------------

# Extra 1: Pairwise scatterplot matrix
if (save_plots) png("plot_extra_pairs.png", width = 800, height = 800)
pairs(mtcars[, c("mpg", "cyl", "disp", "hp", "wt")],
      main = "Scatterplot Matrix of Key mtcars Variables",
      pch = 19,
      col = "dodgerblue4")
if (save_plots) dev.off()

# Extra 2: Horsepower (hp) vs MPG colored by transmission (am)
if (save_plots) png("plot_extra_hp_mpg.png", width = 800, height = 600)
plot(mtcars$hp, mtcars$mpg,
     main = "MPG vs. Horsepower by Transmission",
     xlab = "Gross Horsepower (hp)",
     ylab = "Miles Per Gallon (mpg)",
     pch = 19,
     col = ifelse(mtcars$am == 1, "darkgreen", "firebrick"))
legend("topright",
       legend = c("Manual (am = 1)", "Automatic (am = 0)"),
       col = c("darkgreen", "firebrick"),
       pch = 19)
if (save_plots) dev.off()

# Extra 3: ggplot2 scatter plot with regression line grouped by cylinders
mtcars$cyl_f <- factor(mtcars$cyl, levels = c(4, 6, 8))
mtcars$am_f  <- factor(mtcars$am, levels = c(0, 1),
                       labels = c("Automatic", "Manual"))

p_scatter <- ggplot(mtcars, aes(x = wt, y = mpg, color = cyl_f)) +
  geom_point(size = 3) +
  geom_smooth(method = "lm", se = TRUE, color = "black", linetype = "dashed") +
  labs(title = "MPG vs. Weight Colored by Cylinder Count",
       x = "Weight (1000 lbs)",
       y = "Miles Per Gallon (mpg)",
       color = "Cylinders") +
  theme_minimal()

if (save_plots) {
  ggsave("plot_extra_ggplot_wt_mpg.png", plot = p_scatter, width = 8, height = 6)
} else {
  print(p_scatter)
}

# Extra 4: ggplot2 faceted histograms of mpg by transmission
p_hist <- ggplot(mtcars, aes(x = mpg, fill = am_f)) +
  geom_histogram(bins = 6, color = "white") +
  facet_wrap(~ am_f) +
  labs(title = "MPG Distribution: Automatic vs. Manual",
       x = "Miles Per Gallon (mpg)",
       y = "Count") +
  theme_minimal() +
  theme(legend.position = "none")

if (save_plots) {
  ggsave("plot_extra_ggplot_hist_am.png", plot = p_hist, width = 8, height = 6)
} else {
  print(p_hist)
}

cat("\nFinished running all code and generating plots.\n")

# 3. ggplot2: Scatter plot of wt vs mpg with regression line & cylinder color
ggplot(mtcars, aes(x = wt, y = mpg, color = cyl_f)) +
  geom_point(size = 3) +
  geom_smooth(method = "lm", se = TRUE, color = "black", linetype = "dashed") +
  labs(title = "MPG vs. Weight Colored by Cylinder Count",
       x = "Weight (1000 lbs)",
       y = "Miles Per Gallon (mpg)",
       color = "Cylinders") +
  theme_minimal()

# 4. ggplot2: Faceted histograms of mpg by transmission type
ggplot(mtcars, aes(x = mpg, fill = am_f)) +
  geom_histogram(bins = 6, color = "white") +
  facet_wrap(~ am_f) +
  labs(title = "MPG Distribution: Automatic vs. Manual",
       x = "Miles Per Gallon (mpg)",
       y = "Count") +
  theme_minimal() +
  theme(legend.position = "none")