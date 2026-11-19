### Mock figure for proposal presentation


install.packages(c("ggplot2", "patchwork", "dplyr"))

library(ggplot2)
library(patchwork)
library(dplyr)


set.seed(123)

# Generate simulated data with an approximate target correlation
make_group <- function(n, species, correlations) {
  
  # Generate flowering dates and four environmental variables
  predictors <- list(
    snowmelt_date = runif(n, 80, 160),
    spring_temp = runif(n, -5, 10),
    summer_temp = runif(n, 8, 18),
    summer_precip = runif(n, 0, 200)
  )
  
  # Standardize predictors
  predictors <- as.data.frame(
    lapply(predictors, function(x) as.numeric(scale(x)))
  )
  
  # Generate flowering date with the requested approximate
  # correlations with each environmental variable.
  # Combine the predictors, then add independent noise.
  X <- as.matrix(predictors)
  beta <- correlations
  
  # Scale the combined signal to leave room for noise
  signal <- as.vector(X %*% beta)
  signal <- as.numeric(scale(signal))
  
  flowering <- 0.7 * signal +
    sqrt(1 - 0.7^2) * rnorm(n)
  
  # Standardize flowering dates to the range of the figure
  if (species == "Early") {
    flowering_date <- 100 + 17 * flowering
  } else {
    flowering_date <- 125 + 22 * flowering
  }
  
  data.frame(
    snowmelt_date = predictors$snowmelt_date *
      sd(runif(n, 80, 160)) + 120,
    spring_temp = predictors$spring_temp *
      sd(runif(n, -5, 10)) + 2.5,
    summer_temp = predictors$summer_temp *
      sd(runif(n, 8, 18)) + 13,
    summer_precip = predictors$summer_precip *
      sd(runif(n, 0, 200)) + 100,
    flowering_date = flowering_date,
    species = species
  )
}

# Generate 50 observations per species group
early <- make_group(
  50, "Early",
  c(0.72, -0.65, -0.18, -0.12)
)

late <- make_group(
  50, "Late",
  c(0.28, -0.32, -0.61, -0.58)
)

# Combine and export
flowering_data <- rbind(early, late)

write.csv(
  flowering_data,
  "flowering_data.csv",
  row.names = FALSE
)

# Check the result
head(flowering_data)

getwd()

df <- read.csv("flowering_data.csv")






# Colours matching the reference figure
early_col <- "blue"
late_col  <- "red"

df$species <- factor(
  df$species,
  levels = c("Early", "Late")
)

make_panel <- function(data, xvar, xlabel, group,
                       letter, y_max) {
  
  # Keep only the relevant flowering group
  dat <- data %>%
    filter(species == group) %>%
    filter(
      !is.na(.data[[xvar]]),
      !is.na(flowering_date)
    )
  
  # Use the appropriate colour
  point_col <- if (group == "Early") {
    early_col
  } else {
    late_col
  }
  
  ggplot(
    dat,
    aes(x = .data[[xvar]], y = flowering_date)
  ) +
    geom_point(
      colour = point_col,
      size = 2,
      alpha = 0.5
    ) +
    geom_smooth(
      method = "lm",
      formula = y ~ x,
      se = TRUE,
      colour = point_col,
      fill = point_col,
      alpha = 0.18,
      linewidth = 0.8
    ) +
    scale_y_continuous(
      limits = c(60, y_max),
      breaks = seq(60, y_max, by = 20),
      expand = expansion(mult = c(0, 0.02))
    ) +
    labs(
      title = paste0(
        letter, ". ",
        if (group == "Early") {
          "Early-flowering species"
        } else {
          "Late-flowering species"
        }
      ),
      x = xlabel,
      y = "Date of first flowering (DOY)"
    ) +
    theme_classic(base_size = 10) +
    theme(
      plot.title = element_text(
        size = 10,
        face = "bold"
      ),
      axis.title = element_text(size = 9),
      axis.text = element_text(
        size = 8,
        colour = "black"
      ),
      plot.margin = margin(6, 6, 6, 6)
    )
}
# Early-flowering species
pA <- make_panel(
  df, "snowmelt_date", "Snowmelt date (Day of year)",
  "Early", "A", 140
)

pC <- make_panel(
  df, "spring_temp", "Spring temperature (°C)",
  "Early", "C", 140
)

pE <- make_panel(
  df, "summer_temp", "Summer temperature (°C)",
  "Early", "E", 140
)

pG <- make_panel(
  df, "summer_precip", "Summer precipitation (mm)",
  "Early", "G", 140
)

# Late-flowering species
pB <- make_panel(
  df, "snowmelt_date", "Snowmelt date (Day of year)",
  "Late", "B", 200
)

pD <- make_panel(
  df, "spring_temp", "Spring temperature (°C)",
  "Late", "D", 200
)

pF <- make_panel(
  df, "summer_temp", "Summer temperature (°C)",
  "Late", "F", 200
)

pH <- make_panel(
  df, "summer_precip", "Summer precipitation (mm)",
  "Late", "H", 200
)
final_plot <-
  (pA | pC | pE | pG) /
  (pB | pD | pF | pH)

final_plot