library(tidyverse)
library(magrittr)
library(dplyr)
library(ggplot2)
library(stats)
library(plotly)

# ================================================================
# 1. simple random walk: 
# x = {-1; 1; 0} and y = {-1; 1; 0} -> no coordinates are fixed (only can be calculated), the numbers assigned to each point are relative, and dichotomous
# no drift -> the distribution is uniform, parameters are integers

#' @params: N (number of steps), {x0; y0}: starting coordinates
#' @return: {x; y}: dynamic coordinates - determine the next step 

set.seed(42)
RW_1 <- function(N, x0, y0) {
  # calculate: x and y -> sampled from an uniform distribution
  # repeat for N steps
  # return: data table with x and y
  x <- numeric(N + 1)
  y <- numeric(N + 1)
  x[1] <- x0 
  y[1] <- y0
  for (i in 1:N) {
    x[i + 1] <- x[i] + sample(-1:1, 1)
    y[i + 1] <- y[i] + sample(-1:1, 1)
  }
  
  data.frame(x = x, y = y)
}

lattice_simple <- RW_1(10000, -3, 4)
simple_plot <- plot(lattice_simple, lwd = 0.3, type = "l")

## alternative visualization: geom_point()
simple_ggplot <- ggplot(lattice_simple, aes(x, y)) +
  geom_point(shape = ".")

simple_ggplot


# here: replace size with N, and only x or y coordinates can be used -> maybe add 0 to the possible coordinates (but then, it could be possible that the point just doesnt move - maybe eliminate (0; 0) combinations ?? )
# set.seed(42)
# samples <- sample(coord_x, size = 100, replace = TRUE)
# samples
# samples_y <- sample(coord_y, size = 100, replace = TRUE)
# samples_y

# ================================================================
# 2. 3 dimensional random walk 
# x = {-1; 0; 1}, y = {-1; 0; 1}, z = {-1; 0; 1}

#' @params: similar to 2d random walk, third dimension added
#' @return: data frame with coordinated representing the three dimensions

set.seed(45)
RW_3 <- function(N, x0, y0, z0) {
  x <- numeric(N + 1)
  y <- numeric(N + 1)
  z <- numeric(N + 1)
  x[1] <- x0 
  y[1] <- y0
  z[1] <- z0
  for (i in 1:N) {
    x[i + 1] <- x[i] + sample(-1:1, 1)
    y[i + 1] <- y[i] + sample(-1:1, 1)
    z[i + 1] <- z[i] + sample(-1:1, 1)
  }
  
  data.frame(x = x, y = y, z = z)
}

lattice_3d <- RW_3(10000, 0, 0, 0)

plot_3d <- plot_ly(lattice_3d, x = ~x, y = ~y, z = ~z, type = "scatter3d", mode = "lines", opacity = 1, line = list(width = 1, reverscale = FALSE))
plot_3d

# ================================================================
# 3. self-avoiding lattice random walk 

## 1. create a 3 dimensional cube 
## 