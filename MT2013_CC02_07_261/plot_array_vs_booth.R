options(repr.plot.width = 10, repr.plot.height = 6.5, repr.plot.res = 300)
# ==============================================================================
# Array vs Radix-4 Booth Multiplier - 6 Statistical Plots (MT2013)
# Data source: Yeu_Cau_Ve_6_Bieu_Do_R_MT2013.docx (N = 30 Batches across 5 Modes)
# Usage: Run this script in RStudio or via `Rscript plot_array_vs_booth.R`
#        Exports 6 high-resolution (300 DPI) PNG figures matching LaTeX report.
# ==============================================================================

# Auto-install/load required packages
required_pkgs <- c("ggplot2", "patchwork")
for (pkg in required_pkgs) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    install.packages(pkg, repos = "https://cloud.r-project.org")
  }
}

library(ggplot2)
library(patchwork)

# ==============================================================================
# 0. Global Styling & Color Palette
# ==============================================================================
col_array <- "#C0392B" # Red (Square: shape = 15)
col_booth <- "#1F618D" # Blue (Circle: shape = 16)

theme_report <- function(base_size = 11) {
  theme_bw(base_size = base_size, base_family = "serif") +
    theme(
      plot.title       = element_text(face = "bold", size = base_size + 1, hjust = 0.5),
      axis.title       = element_text(face = "bold", size = base_size),
      axis.text        = element_text(color = "black", size = base_size - 1),
      legend.title     = element_text(face = "bold", size = base_size - 0.5),
      legend.text      = element_text(size = base_size - 1),
      legend.background = element_rect(fill = "white", color = "gray75", size = 0.4),
      panel.grid.major = element_line(linetype = "dashed", color = "gray85", size = 0.4),
      panel.grid.minor = element_blank(),
      panel.border     = element_rect(color = "black", size = 0.7)
    )
}

# ==============================================================================
# 1. Master Dataset (N = 30 Batches across 5 Modes)
# ==============================================================================
df <- data.frame(
  Batch = 1:30,
  Mode = factor(rep(0:4, each = 6), levels = 0:4, labels = paste("Mode", 0:4)),
  Mode_Label = factor(
    rep(c("Low Switching", "Sequential", "Alt. 0x55/0xAA", "Random", "Alt. 0x00/0xFF"), each = 6),
    levels = c("Low Switching", "Sequential", "Alt. 0x55/0xAA", "Random", "Alt. 0x00/0xFF")
  ),
  Total_TC = c(
    221, 154, 143, 234, 175, 171,
    4707, 4685, 4676, 4789, 4672, 4801,
    13282, 12882, 12880, 12945, 13073, 13088,
    8108, 8158, 7863, 8137, 7951, 8129,
    15779, 15575, 15809, 15634, 15356, 15513
  ),
  f_sw = c(
    0.7239, 0.5045, 0.4684, 0.7665, 0.5732, 0.5601,
    15.4186, 15.3466, 15.3171, 15.6872, 15.3040, 15.7265,
    43.5076, 42.1973, 42.1908, 42.4037, 42.8230, 42.8721,
    26.5592, 26.7230, 25.7567, 26.6542, 26.0449, 26.6280,
    51.6870, 51.0187, 51.7852, 51.2120, 50.3014, 50.8156
  ),
  Toggle = c(
    11.583, 8.071, 7.495, 12.264, 9.172, 8.962,
    246.698, 245.545, 245.073, 250.996, 244.864, 251.625,
    696.122, 675.157, 675.052, 678.459, 685.168, 685.954,
    424.948, 427.568, 412.107, 426.468, 416.719, 426.048,
    826.992, 816.300, 828.564, 819.392, 804.822, 813.050
  ),
  Arr_Pdyn   = c(rep(1.0, 6), rep(4.0, 6), rep(8.0, 6), rep(6.0, 6), rep(9.0, 6)),
  Arr_Edyn   = c(rep(19.08, 6), rep(76.32, 6), rep(152.64, 6), rep(114.48, 6), rep(171.72, 6)),
  Booth_Pdyn = c(rep(1.0, 6), rep(3.0, 6), rep(7.0, 6), rep(5.0, 6), rep(8.0, 6)),
  Booth_Edyn = c(rep(19.08, 6), rep(57.24, 6), rep(133.56, 6), rep(95.40, 6), rep(152.64, 6))
)

# ==============================================================================
# FIGURE 1: fig1_boxplot_fsw.png (Boxplot + Jitter + Mean)
# ==============================================================================
set.seed(42)
p1 <- ggplot(df, aes(x = Mode, y = f_sw)) +
  geom_boxplot(fill = "gray92", color = "black", width = 0.5, outlier.shape = NA) +
  geom_jitter(width = 0.12, size = 2.2, alpha = 0.75, color = col_booth) +
  stat_summary(fun = mean, geom = "point", shape = 18, size = 3.5, color = col_array) +
  labs(
    title = "Distribution of Per-bit Switching Frequency Across Operating Modes",
    x = "Operating Mode",
    y = expression(bold("Per-bit Switching Frequency " * italic(f)[sw] * " (MHz)"))
  ) +
  theme_report()

ggsave("fig1_boxplot_fsw.png", plot = p1, width = 7.5, height = 5.0, dpi = 600)

# ==============================================================================
# FIGURE 2: fig_power_energy_bars.png (Grouped Bar Chart 1x2: P_dyn & E_dyn)
# ==============================================================================
df_mode_summary <- data.frame(
  Mode = factor(rep(paste("Mode", 0:4), 2), levels = paste("Mode", 0:4)),
  Architecture = factor(
    rep(c("Array Multiplier", "Radix-4 Booth"), each = 5),
    levels = c("Array Multiplier", "Radix-4 Booth")
  ),
  Pdyn = c(1.0, 4.0, 8.0, 6.0, 9.0, 1.0, 3.0, 7.0, 5.0, 8.0),
  Edyn = c(19.08, 76.32, 152.64, 114.48, 171.72, 19.08, 57.24, 133.56, 95.40, 152.64)
)

p2_a <- ggplot(df_mode_summary, aes(x = Mode, y = Pdyn, fill = Architecture)) +
  geom_col(position = position_dodge(width = 0.72), width = 0.65, color = "black", size = 0.35) +
  geom_text(
    aes(label = sprintf("%.1f", Pdyn)),
    position = position_dodge(width = 0.72),
    vjust = -0.4, size = 3.1, family = "serif"
  ) +
  scale_fill_manual(values = c("Array Multiplier" = col_array, "Radix-4 Booth" = col_booth)) +
  scale_y_continuous(limits = c(0, 11), expand = expansion(mult = c(0, 0.02))) +
  labs(
    title = "(a) Dynamic Power Comparison",
    x = "Operating Mode",
    y = expression(bold("Dynamic Power " * italic(P)[dyn] * " (mW)")),
    fill = "Architecture"
  ) +
  theme_report() +
  theme(legend.position = "top")

p2_b <- ggplot(df_mode_summary, aes(x = Mode, y = Edyn, fill = Architecture)) +
  geom_col(position = position_dodge(width = 0.72), width = 0.65, color = "black", size = 0.35) +
  geom_text(
    aes(label = sprintf("%.1f", Edyn)),
    position = position_dodge(width = 0.72),
    vjust = -0.4, size = 3.1, family = "serif"
  ) +
  scale_fill_manual(values = c("Array Multiplier" = col_array, "Radix-4 Booth" = col_booth)) +
  scale_y_continuous(limits = c(0, 200), expand = expansion(mult = c(0, 0.02))) +
  labs(
    title = "(b) Dynamic Energy Comparison",
    x = "Operating Mode",
    y = expression(bold("Dynamic Energy " * italic(E)[dyn] * " (nJ)")),
    fill = "Architecture"
  ) +
  theme_report() +
  theme(legend.position = "top")

p2 <- (p2_a | p2_b) + plot_layout(guides = "collect") & theme(legend.position = "top")
ggsave("fig_power_energy_bars.png", plot = p2, width = 11.5, height = 5.0, dpi = 600)

# ==============================================================================
# FIGURE 3: fig_mode4_normal.png (Mode 4 Normal Density & Right-Tail Probability)
# ==============================================================================
mode4_tc <- df$Total_TC[df$Mode == "Mode 4"]
mu_4     <- mean(mode4_tc)   # 15611.00
sd_4     <- sd(mode4_tc)     # 169.64
y0       <- 15750
prob_gt  <- pnorm(y0, mean = mu_4, sd = sd_4, lower.tail = FALSE) # 0.2063 (20.63%)

x_shade <- seq(y0, 16220, length.out = 300)
df_shade <- data.frame(x = x_shade, y = dnorm(x_shade, mean = mu_4, sd = sd_4))
df_obs4  <- data.frame(x = mode4_tc, y = 0)

p3 <- ggplot(data.frame(x = c(15000, 16220)), aes(x = x)) +
  geom_area(data = df_shade, aes(x = x, y = y), fill = col_array, alpha = 0.35) +
  stat_function(fun = dnorm, args = list(mean = mu_4, sd = sd_4), color = col_booth, size = 1.1) +
  geom_vline(xintercept = mu_4, linetype = "dashed", color = "black", size = 0.8) +
  geom_vline(xintercept = y0, linetype = "dotted", color = col_array, size = 0.9) +
  geom_point(data = df_obs4, aes(x = x, y = y), shape = 16, size = 2.6, color = "black") +
  annotate(
    "text", x = mu_4 - 35, y = dnorm(mu_4, mu_4, sd_4) * 0.95,
    label = sprintf("mu == %.2f", mu_4), parse = TRUE, hjust = 1, family = "serif", size = 3.6
  ) +
  annotate(
    "text", x = y0 + 25, y = dnorm(y0, mu_4, sd_4) * 1.15,
    label = sprintf("P(Total TC > %d) = %.2f%%", y0, prob_gt * 100),
    hjust = 0, color = col_array, fontface = "bold", family = "serif", size = 3.7
  ) +
  scale_x_continuous(limits = c(15000, 16220), breaks = seq(15000, 16200, by = 200)) +
  labs(
    title = expression(bold("Mode 4 Normal Distribution: ") * italic(N)(15611.00 * ", " * 169.64^2)),
    x = "Total Input Transitions Total TC (counts)",
    y = expression(bold("Probability Density " * italic(f)(y)))
  ) +
  theme_report()

ggsave("fig_mode4_normal.png", plot = p3, width = 7.5, height = 5.0, dpi = 600)

# ==============================================================================
# FIGURE 4: fig_lsd_intervals.png (95% Fisher's LSD Confidence Intervals)
# ==============================================================================
aov_fit  <- aov(f_sw ~ Mode, data = df)
ms_error <- summary(aov_fit)[[1]][["Mean Sq"]][2]
df_error <- summary(aov_fit)[[1]][["Df"]][2]
t_crit   <- qt(0.975, df = df_error)
n_per_gp <- 6
lsd_val  <- t_crit * sqrt(2 * ms_error / n_per_gp) # 0.4680 MHz

mode_means <- tapply(df$f_sw, df$Mode, mean)
pairs_idx  <- combn(5, 2)
lsd_df <- do.call(rbind, lapply(seq_len(ncol(pairs_idx)), function(k) {
  i <- pairs_idx[1, k]
  j <- pairs_idx[2, k]
  # Order so difference is positive (higher mean - lower mean)
  if (mode_means[i] >= mode_means[j]) {
    hi <- i; lo <- j
  } else {
    hi <- j; lo <- i
  }
  diff_val <- unname(mode_means[hi] - mode_means[lo])
  data.frame(
    Pair = sprintf("Mode %d - Mode %d", hi - 1, lo - 1),
    Diff = diff_val,
    Lower = diff_val - lsd_val,
    Upper = diff_val + lsd_val
  )
}))

# Sort from largest difference at top to smallest at bottom
lsd_df <- lsd_df[order(lsd_df$Diff), ]
lsd_df$Pair <- factor(lsd_df$Pair, levels = lsd_df$Pair)

p4 <- ggplot(lsd_df, aes(x = Diff, y = Pair)) +
  geom_vline(xintercept = 0, linetype = "dashed", color = col_array, size = 0.8) +
  geom_errorbarh(aes(xmin = Lower, xmax = Upper), height = 0.25, color = col_booth, size = 0.8) +
  geom_point(size = 2.6, color = col_booth, shape = 16) +
  geom_text(
    aes(label = sprintf("+%.4f [%.4f, %.4f]", Diff, Lower, Upper)),
    hjust = -0.08, size = 2.9, family = "serif"
  ) +
  scale_x_continuous(limits = c(-2, 68)) +
  labs(
    title = sprintf("95%% Fisher's LSD Confidence Intervals (LSD = %.4f MHz)", lsd_val),
    x = "Difference in Mean Switching Frequency (MHz)",
    y = "Mode Pair Comparison"
  ) +
  theme_report()

ggsave("fig_lsd_intervals.png", plot = p4, width = 8.5, height = 5.5, dpi = 600)

# ==============================================================================
# FIGURE 5: fig2_regression_comparison.png (OLS Linear Regression Comparison)
# ==============================================================================
df_reg <- rbind(
  data.frame(f_sw = df$f_sw, Pdyn = df$Arr_Pdyn, Architecture = "Array Multiplier"),
  data.frame(f_sw = df$f_sw, Pdyn = df$Booth_Pdyn, Architecture = "Radix-4 Booth")
)
df_reg$Architecture <- factor(df_reg$Architecture, levels = c("Array Multiplier", "Radix-4 Booth"))

lm_arr   <- lm(Arr_Pdyn ~ f_sw, data = df)
lm_booth <- lm(Booth_Pdyn ~ f_sw, data = df)

eq_arr <- sprintf(
  "Array: P[dyn] == %.4f + %.4f * f[sw] ~~ (R^2 == %.4f)",
  coef(lm_arr)[1], coef(lm_arr)[2], summary(lm_arr)$r.squared
)
eq_booth <- sprintf(
  "Booth: P[dyn] == %.4f + %.4f * f[sw] ~~ (R^2 == %.4f)",
  coef(lm_booth)[1], coef(lm_booth)[2], summary(lm_booth)$r.squared
)

p5 <- ggplot(df_reg, aes(x = f_sw, y = Pdyn, color = Architecture, shape = Architecture, fill = Architecture)) +
  geom_smooth(method = "lm", se = TRUE, alpha = 0.18, size = 1.0) +
  geom_point(size = 2.4, alpha = 0.85) +
  scale_color_manual(values = c("Array Multiplier" = col_array, "Radix-4 Booth" = col_booth)) +
  scale_fill_manual(values  = c("Array Multiplier" = col_array, "Radix-4 Booth" = col_booth)) +
  scale_shape_manual(values = c("Array Multiplier" = 15, "Radix-4 Booth" = 16)) +
  annotate("text", x = 2, y = 9.2, label = eq_arr, parse = TRUE, hjust = 0, color = col_array, family = "serif", size = 3.5) +
  annotate("text", x = 2, y = 8.3, label = eq_booth, parse = TRUE, hjust = 0, color = col_booth, family = "serif", size = 3.5) +
  labs(
    title = expression(bold("Linear Regression of Dynamic Power ") * italic(P)[dyn] * bold(" vs. ") * italic(f)[sw]),
    x = expression(bold("Per-bit Switching Frequency " * italic(f)[sw] * " (MHz)")),
    y = expression(bold("Dynamic Power " * italic(P)[dyn] * " (mW)"))
  ) +
  theme_report() +
  theme(legend.position = "bottom")

ggsave("fig2_regression_comparison.png", plot = p5, width = 8.0, height = 5.5, dpi = 600)

# ==============================================================================
# FIGURE 6: fig_regression_diagnostics.png (Residuals vs Fitted & Normal Q-Q)
# ==============================================================================
df_diag <- rbind(
  data.frame(
    Fitted = fitted(lm_arr),
    Resid  = residuals(lm_arr),
    Architecture = "Array Multiplier"
  ),
  data.frame(
    Fitted = fitted(lm_booth),
    Resid  = residuals(lm_booth),
    Architecture = "Radix-4 Booth"
  )
)
df_diag$Architecture <- factor(df_diag$Architecture, levels = c("Array Multiplier", "Radix-4 Booth"))

p6_a <- ggplot(df_diag, aes(x = Fitted, y = Resid, color = Architecture, shape = Architecture)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "black", size = 0.7) +
  geom_point(size = 2.3, alpha = 0.85) +
  scale_color_manual(values = c("Array Multiplier" = col_array, "Radix-4 Booth" = col_booth)) +
  scale_shape_manual(values = c("Array Multiplier" = 15, "Radix-4 Booth" = 16)) +
  labs(
    title = "(a) Residuals vs. Fitted Values",
    x = expression(bold("Fitted Values " * hat(italic(P))[dyn] * " (mW)")),
    y = expression(bold("Residuals " * italic(e)[k] * " (mW)"))
  ) +
  theme_report()

p6_b <- ggplot(df_diag, aes(sample = Resid, color = Architecture, shape = Architecture)) +
  stat_qq(size = 2.3, alpha = 0.85) +
  stat_qq_line(size = 0.8) +
  scale_color_manual(values = c("Array Multiplier" = col_array, "Radix-4 Booth" = col_booth)) +
  scale_shape_manual(values = c("Array Multiplier" = 15, "Radix-4 Booth" = 16)) +
  labs(
    title = "(b) Normal Q-Q Plot of Residuals",
    x = "Theoretical Quantiles",
    y = "Ordered Residuals (mW)"
  ) +
  theme_report()

p6 <- (p6_a | p6_b) + plot_layout(guides = "collect") & theme(legend.position = "bottom")
ggsave("fig_regression_diagnostics.png", plot = p6, width = 11.5, height = 5.0, dpi = 600)

# Display all 6 plots when running in browser/interactive sessions (e.g., rdrr.io)
print(p1)
print(p2)
print(p3)
print(p4)
print(p5)
print(p6)

message("Successfully generated all 6 PNG figures at 300 DPI.")
