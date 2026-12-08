library(ggplot2)

# 1. Create dataset
df <- data.frame(
  model = c(
    "Crude OR:\n1.10 (0.95–1.27)",
    "Model 1 (Demographics):\n1.19 (1.03–1.37)",
    "Model 2 (Demographics + SDOH):\n1.14 (0.99–1.32)",
    "Final Adjusted Model:\n1.12 (0.97–1.29)"
  ),
  or    = c(1.10, 1.19, 1.14, 1.12),
  lower = c(0.95, 1.03, 0.99, 0.97),
  upper = c(1.27, 1.37, 1.32, 1.29),
  y     = 4:1
)


# 2. Create plot
ggplot(df, aes(x = or, y = y)) +
  # Reference line at OR = 1.0 (vertical dotted line)
  geom_vline(
    xintercept = 1.0,
    linetype = "dotted", # Change to "dashed" for a dashed line
    color = "#334155",
    linewidth = 0.9
  ) +
  # Light horizontal guidelines extending right from the y-axis (x = 0.5)
  geom_segment(
    aes(x = 0.5, xend = 1.9, y = y, yend = y),
    color = "#e2e8f0",
    linewidth = 0.5
  ) +
  # Line connecting point estimates
  geom_path(color = "#be123c", linewidth = 1.1, alpha = 0.7) +
  # 95% confidence interval error bars
  geom_errorbar(
    aes(xmin = lower, xmax = upper),
    orientation = "y",
    width = 0.14,
    linewidth = 0.9,
    color = "#be123c"
  ) +
  # Point estimates for each model's odds ratio
  geom_point(color = "#be123c", size = 4) +
  # X-axis settings: anchor left end (y-axis intersection) at 0.5 (expand = c(0, 0) removes padding)
  scale_x_continuous(
    name = "Odds Ratio (95% CI)",
    limits = c(0.5, 2.0),
    breaks = c(0.5, 1.0, 1.5, 2.0),
    expand = c(0, 0)
  ) +
  # Y-axis settings: display model names and adjust bottom padding (x-axis intersection)
  scale_y_continuous(
    breaks = df$y,
    labels = df$model,
    limits = c(0.4, 4.5),
    expand = c(0, 0)
  ) +
  # Prevent clipping if annotations extend outside the plot area
  coord_cartesian(clip = "off") +
  # Classic theme displaying x- and y-axis lines
  theme_classic(base_size = 12) +
  theme(
    axis.title.y = element_blank(),
    axis.title.x = element_text(margin = margin(t = 10), face = "bold", color = "#1e293b"),
    axis.text.y  = element_text(hjust = 1, color = "#1e293b", size = 10, lineheight = 1.15),
    axis.text.x  = element_text(color = "#1e293b", size = 10),
    axis.line    = element_line(color = "#334155", linewidth = 0.7),
    axis.ticks   = element_line(color = "#334155"),
    # Set wide right margin for annotations (around 20 is fine if no annotations are needed)
    plot.margin  = margin(15, 140, 15, 15)
  )
