# Descriptive Statistics Project: Urban Noise in Madrid (2025)
# Sofía Muñiz Garzón - Statistics I (UFV)
# Data: https://datos.madrid.es/dataset/211356-0-contaminacion-acustica

# Load dataset
raw_noise <- read.csv(
  "ruido_mensual_acumulado.csv",
  sep = ";",
  dec = ",",
  na.strings = c("N/D", "", "NA"),
  fileEncoding = "ISO-8859-1",
  stringsAsFactors = FALSE
)

names(raw_noise) <- c(
  "Station", "Name", "Year", "Month",
  "Ld", "Le", "Ln", "LAeq",
  "L1", "L10", "L50", "L90", "L99"
)

# Filter to 2025 and add Season + Day-Night difference
noise2025 <- subset(raw_noise, Year == 2025)

noise2025$Season <- ifelse(
  noise2025$Month %in% c(12, 1, 2), "Winter",
  ifelse(
    noise2025$Month %in% c(3, 4, 5), "Spring",
    ifelse(noise2025$Month %in% c(6, 7, 8), "Summer", "Autumn")
  )
)
noise2025$Season <- factor(
  noise2025$Season,
  levels = c("Winter", "Spring", "Summer", "Autumn")
)
noise2025$DayNightDiff <- noise2025$Ld - noise2025$Ln

cat("2025 observations (n):", nrow(noise2025), "\n")
cat("Unique stations:", length(unique(noise2025$Station)), "\n")
cat("Missing values in 2025:", sum(is.na(noise2025)), "\n\n")

# Descriptive statistics
quant_vars <- c("Ld", "Le", "Ln", "LAeq", "L10", "L90", "DayNightDiff")

compute_stats <- function(x) {
  c(
    Min    = min(x, na.rm = TRUE),
    Q1     = unname(quantile(x, probs = 0.25, na.rm = TRUE)),
    Median = median(x, na.rm = TRUE),
    Mean   = mean(x, na.rm = TRUE),
    Q3     = unname(quantile(x, probs = 0.75, na.rm = TRUE)),
    Max    = max(x, na.rm = TRUE),
    Range  = diff(range(x, na.rm = TRUE)),
    IQR    = IQR(x, na.rm = TRUE),
    Var    = var(x, na.rm = TRUE),
    SD     = sd(x, na.rm = TRUE),
    CV_pct = (sd(x, na.rm = TRUE) / mean(x, na.rm = TRUE)) * 100
  )
}

stats_mat <- t(sapply(noise2025[, quant_vars], compute_stats))
stats_tbl <- data.frame(
  Variable = c("Ld", "Le", "Ln", "LAeq", "L10", "L90", "Ld - Ln"),
  round(stats_mat, 2),
  row.names = NULL
)
print(stats_tbl, row.names = FALSE)

# Outliers (1.5 * IQR rule) and residential limits
core_vars <- c("Ld", "Le", "Ln", "LAeq", "L10", "L90")

outlier_summary <- data.frame(
  Variable = core_vars,
  Lower_Fence = numeric(length(core_vars)),
  Upper_Fence = numeric(length(core_vars)),
  Low_Outliers = integer(length(core_vars)),
  High_Outliers = integer(length(core_vars)),
  stringsAsFactors = FALSE
)

for (i in seq_along(core_vars)) {
  v <- core_vars[i]
  x <- noise2025[[v]]
  q1 <- quantile(x, 0.25)
  q3 <- quantile(x, 0.75)
  iqr_val <- IQR(x)
  lo <- q1 - 1.5 * iqr_val
  hi <- q3 + 1.5 * iqr_val
  outlier_summary$Lower_Fence[i]   <- round(lo, 2)
  outlier_summary$Upper_Fence[i]   <- round(hi, 2)
  outlier_summary$Low_Outliers[i]  <- sum(x < lo)
  outlier_summary$High_Outliers[i] <- sum(x > hi)
}

cat("\nOutliers (1.5 * IQR):\n")
print(outlier_summary, row.names = FALSE)

pct_ld_over65 <- mean(noise2025$Ld > 65) * 100
pct_ln_over55 <- mean(noise2025$Ln > 55) * 100
cat(sprintf("\nLd > 65 dBA: %d / %d (%.1f%%)\n",
            sum(noise2025$Ld > 65), nrow(noise2025), pct_ld_over65))
cat(sprintf("Ln > 55 dBA: %d / %d (%.1f%%)\n",
            sum(noise2025$Ln > 55), nrow(noise2025), pct_ln_over55))

# Correlations and seasonal summary
cat("\nCorrelations:\n")
print(round(cor(noise2025[, core_vars]), 3))

season_stats <- aggregate(
  LAeq ~ Season,
  data = noise2025,
  FUN = function(x) c(Mean = mean(x), Median = median(x), SD = sd(x))
)
season_tbl <- data.frame(
  Season = season_stats$Season,
  round(season_stats$LAeq, 2)
)
cat("\nSeasonal LAeq:\n")
print(season_tbl, row.names = FALSE)

# Save plots to figures/
if (!dir.exists("figures")) dir.create("figures")

# Histograms
png("figures/histograms_laeq_ln.png", width = 1200, height = 560, res = 130)
par(mfrow = c(1, 2), mar = c(4.4, 4.2, 3.0, 1.0))

hist(noise2025$LAeq, breaks = 18, col = "steelblue", border = "white",
     main = "Distribution of 24-Hour Noise (LAeq)",
     xlab = "LAeq (dBA)", ylab = "Frequency (station-months)",
     xlim = c(45, 75))
abline(v = mean(noise2025$LAeq), col = "firebrick", lwd = 2, lty = 2)
abline(v = median(noise2025$LAeq), col = "darkgreen", lwd = 2, lty = 1)
legend("topleft",
       legend = c(sprintf("Mean (%.2f)", mean(noise2025$LAeq)),
                  sprintf("Median (%.2f)", median(noise2025$LAeq))),
       col = c("firebrick", "darkgreen"), lwd = 2,
       lty = c(2, 1), bty = "n", cex = 0.85)

hist(noise2025$Ln, breaks = 18, col = "coral2", border = "white",
     main = "Distribution of Nighttime Noise (Ln)",
     xlab = "Ln (dBA)", ylab = "Frequency (station-months)",
     xlim = c(42, 74), ylim = c(0, 62))
abline(v = mean(noise2025$Ln), col = "navy", lwd = 2, lty = 2)
abline(v = median(noise2025$Ln), col = "black", lwd = 2, lty = 1)
abline(v = 55, col = "darkmagenta", lwd = 2, lty = 3)
legend("topright",
       legend = c(sprintf("Mean (%.2f)", mean(noise2025$Ln)),
                  sprintf("Median (%.2f)", median(noise2025$Ln)),
                  "55 dBA limit"),
       col = c("navy", "black", "darkmagenta"), lwd = 2,
       lty = c(2, 1, 3), bty = "n", cex = 0.85)
dev.off()

# Scatterplot
fit_ln_ld <- lm(Ln ~ Ld, data = noise2025)
coef_fit  <- coef(fit_ln_ld)
r_val     <- cor(noise2025$Ld, noise2025$Ln)
is_park   <- noise2025$Name == "Casa de Campo"

png("figures/scatter_ld_ln.png", width = 950, height = 640, res = 130)
par(mar = c(4.5, 4.5, 3.2, 1.5))
plot(noise2025$Ld[!is_park], noise2025$Ln[!is_park],
     pch = 19, col = rgb(0.18, 0.45, 0.72, 0.65),
     xlim = c(46, 77), ylim = c(42, 74),
     main = "Daytime (Ld) vs. Nighttime (Ln) Noise Levels in Madrid (2025)",
     xlab = "Daytime Noise Level, Ld (dBA)",
     ylab = "Nighttime Noise Level, Ln (dBA)")
grid(col = "gray85")
points(noise2025$Ld[is_park], noise2025$Ln[is_park],
       pch = 17, col = "forestgreen", cex = 1.1)
abline(fit_ln_ld, col = "firebrick", lwd = 2)
abline(a = 0, b = 1, col = "gray40", lwd = 1.5, lty = 2)
legend("topleft",
       legend = c("Urban stations (n = 360)",
                  "Casa de Campo (n = 12)",
                  sprintf("Linear fit: Ln = %.2f + %.3f Ld (r = %.3f)",
                          coef_fit[1], coef_fit[2], r_val),
                  "Reference line (Ln = Ld)"),
       col = c(rgb(0.18, 0.45, 0.72, 0.85), "forestgreen",
               "firebrick", "gray40"),
       pch = c(19, 17, NA, NA), lty = c(NA, NA, 1, 2),
       lwd = c(NA, NA, 2, 1.5), bty = "n", cex = 0.85)
dev.off()

# Multi-indicator boxplot
png("figures/boxplot_indicators.png", width = 980, height = 580, res = 130)
par(mar = c(4.2, 4.5, 3.2, 1.2))
boxplot(noise2025[, core_vars],
        col = c("lightblue", "lightsteelblue", "salmon",
                "khaki", "plum2", "lightgreen"),
        main = "Comparison of Acoustic Indicators in Madrid (2025)",
        xlab = "Indicator", ylab = "Sound Level (dBA)",
        outline = TRUE)
grid(nx = NA, ny = NULL, col = "gray85")
dev.off()

# Grouped boxplots by station and season
rep_names <- c("Casa de Campo", "Tres Olivos", "Vallecas",
               "Plaza del Carmen", "Plaza de España", "Gregorio Marañón")
rep_short <- c("Casa de\nCampo", "Tres\nOlivos", "Vallecas",
               "Plaza del\nCarmen", "Plaza de\nEspaña", "Gregorio\nMarañón")
sub_rep <- subset(noise2025, Name %in% rep_names)
sub_rep$Name <- factor(sub_rep$Name, levels = rep_names)

png("figures/boxplot_station_season.png", width = 1240, height = 590, res = 130)
par(mfrow = c(1, 2), mar = c(5.2, 4.2, 3.2, 1.0))

boxplot(LAeq ~ Name, data = sub_rep, names = rep_short, las = 2,
        col = c("forestgreen", "darkseagreen3", "khaki",
                "lightsalmon", "coral2", "firebrick3"),
        main = "24-Hour Noise (LAeq) by Station",
        xlab = "", ylab = "LAeq (dBA)", cex.axis = 0.8)
abline(h = 65, col = "navy", lty = 2, lwd = 1.5)
legend("topleft", legend = "65 dBA ref.", col = "navy",
       lty = 2, lwd = 1.5, bty = "n", cex = 0.8)

boxplot(LAeq ~ Season, data = noise2025,
        col = c("lightblue", "lightgreen", "moccasin", "tan2"),
        main = "24-Hour Noise (LAeq) by Season",
        xlab = "Season", ylab = "LAeq (dBA)")
abline(h = 65, col = "navy", lty = 2, lwd = 1.5)
dev.off()
