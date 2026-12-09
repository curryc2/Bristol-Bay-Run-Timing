require(here)
require(tidyverse)
require(dplyr)
require(rstan)


dir.figs <- here("figs")
dir.create(dir.figs, recursive=TRUE)


#Pull in data 
source(here("R/Catch and Lagged Escapement.R"))

CE_data <- CE_data[loc.fit.years,]
CPUE_data <- CPUE_data[loc.fit.years,]/1000

#Pull in V5

version <- "v5"
stan.fit <- readRDS(here("output", paste0("stan_fit_", version, ".rds")))
pars <- rstan::extract(stan.fit)

#Pull in V6-2

version <- "v6-2"
stan.fit.v6.2 <- readRDS(here("output", paste0("stan_fit_", version, ".rds")))
pars.v6.2 <- rstan::extract(stan.fit.v6.2)

#Convert data to appropriate format
library(ggplot2)
library(dplyr)
library(tidyr)

pred_CE_median <- apply(pars$pred_CE, c(2, 3), median)

rownames(pred_CE_median) <- rownames(CE_data)
colnames(pred_CE_median) <- colnames(CE_data)


# Add year column from row names
CE_long <- CE_data %>%
  tibble::rownames_to_column("year") %>%
  pivot_longer(
    -year,
    names_to = "jdate",
    values_to = "CE"
  )

CPUE_long <- CPUE_data %>%
  tibble::rownames_to_column("year") %>%
  pivot_longer(
    -year,
    names_to = "jdate",
    values_to = "CPUE"
  )%>%
  mutate(
    year = as.integer(year),
    jdate = as.integer(jdate)
  ) %>%
  complete(
    year,
    jdate = 161:225,
    fill = list(CPUE = 0)
  ) %>%
  arrange(year, jdate)%>% 
  mutate(
    year = as.character(year),
    jdate = as.character(jdate))


Pred_long <- as.data.frame(pred_CE_median) %>%
  tibble::rownames_to_column("year") %>%
  pivot_longer(
    -year,
    names_to = "jdate",
    values_to = "Predicted CE Baywide"
  )


#V6-2
#Convert data to appropriate format

pred_CE_median.v6 <- apply(pars.v6.2$pred_CE, c(2, 3), median)

rownames(pred_CE_median.v6) <- rownames(CE_data)
colnames(pred_CE_median.v6) <- colnames(CE_data)

Pred_long.v6 <- as.data.frame(pred_CE_median.v6) %>%
  tibble::rownames_to_column("year") %>%
  pivot_longer(
    -year,
    names_to = "jdate",
    values_to = "Predicted CE Regression"
  )

plot_data <- CE_long %>%
  left_join(Pred_long, by = c("year", "jdate")) %>%
  left_join(Pred_long.v6, by = c("year", "jdate")) %>%
  left_join(CPUE_long, by = c("year", "jdate"))




####Plot

fit <- ggplot(plot_data, aes(x = as.numeric(jdate))) +
  geom_col(aes(y = CE),
           fill = "grey70",
           width = 1) +
  geom_line(aes(y = `Predicted CE Baywide`, colour = "Predicted CE Baywide"),
            linewidth = 1) +
  geom_line(aes(y = `Predicted CE Regression`, colour = "Predicted CE Regression"),
            linewidth = 1) +
  scale_color_manual(
    name = "",
    values = c(
      "Predicted CE Baywide" = "red",
      "Predicted CE Regression" = "blue"
    )
  ) +
  facet_wrap(~year, scales = "free_y") +
  theme_bw() +
  theme(
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    axis.text.x = element_text(size = 16),
    axis.text.y = element_text(size = 16),
    axis.title = element_text(size = 20, face = "bold"),
    legend.text = element_text(size = 20),
    legend.title = element_text(size = 20)
  ) +
  labs(
    x = "Julian day",
    y = "Catch/Escapement"
  )

ggsave(filename = here(dir.figs,paste0("fit_comparison.png")),
       plot = fit,
       width = 30,
       height = 24,
       dpi = 300)
