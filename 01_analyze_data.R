## Here we look at the output of our simulations.

rm(list = ls())

library(tidyverse)
library(patchwork)

theme_set(theme_classic())

# Read the data
data <- read_csv("output.csv")

data %>%
  group_by(turn) %>%
  summarize(across())

# Function to plot ribbon through time
plot_data <- function(data, variable, prop = 0.95, xlab = NULL, ylab = NULL, fill = "gray", alpha = 0.3) {

  # data: dataset
  # x: name of the variable
  # prop: proportion of data for quantile interval
  # xlab, ylab: axis labels
  # fill: color of the ribbon
  # alpha: transparency

  # Labels
  if (is.null(xlab)) xlab <- "turn"
  if (is.null(ylab)) ylab <- variable

  # Separate column
  data$x_ <- data[[variable]]

  # Keep only what is needed
  data <- data %>% select(game, turn, x_)

  # Summarize
  data <- data %>%
    group_by(turn) %>%
    summarize(
      meanx = mean(x_),
      upperx = quantile(x_, 1 - (1 - prop) / 2),
      lowerx = quantile(x_, (1 - prop) / 2)
    )

  # Plot
  data %>%
    ggplot(aes(x = turn)) +
    geom_ribbon(aes(ymin = lowerx, ymax = upperx), fill = fill, alpha = alpha) +
    geom_step(aes(y = meanx)) +
    xlab(xlab) +
    ylab(ylab) +
    geom_hline(yintercept = 0, linetype = 2)

}

# Plot
p1 <- plot_data(data, "E", xlab = "Turn", ylab = "Energy", fill = "goldenrod")
p2 <- plot_data(data, "C", xlab = "Turn", ylab = "Charisma", fill = "lightgreen")
p3 <- plot_data(data, "K", xlab = "Turn", ylab = "Knowledge", fill = "lightblue")
p4 <- plot_data(data, "npubs", xlab = "Turn", ylab = "Publications", fill = "black")

# Combine
plot <- wrap_plots(p1, p2, p3, p4, nrow = 1)

# Plot
p1_ <- plot_data(data, "B1", xlab = "Turn", ylab = "Theory")
p2_ <- plot_data(data, "B2", xlab = "Turn", ylab = "Methods")
p3_ <- plot_data(data, "B3", xlab = "Turn", ylab = "Results")
p4_ <- plot_data(data, "B4", xlab = "Turn", ylab = "Discussion")

# Combine
plot_ <- wrap_plots(p1_, p2_, p3_, p4_, nrow = 1)

# Combine
P <- wrap_plots(plot, plot_, ncol = 1)

# Save
ggsave("plots/output.png", P, width = 7, height = 3.5, dpi = 300)
