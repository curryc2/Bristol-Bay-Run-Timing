require(here)
require(tidyverse)
require(dplyr)
require(rstan)

# Control Section ==================================
version <- "v6-2"

dir.figs <- here("figs",version)
dir.create(dir.figs, recursive=TRUE)

# Load Fitted Model =============
stan.fit <- readRDS(here("output", paste0("stan_fit_", version, ".rds")))

pars <- rstan::extract(stan.fit)

stan.fit.v6.2 <- stan.fit

# Create output director

#--------------------------------------------------
# Basic summary
#--------------------------------------------------
print(stan.fit)

# Summary table
summary(stan.fit)$summary

RPI_slp <- rstan::extract(stan.fit, pars = "RPI_slp")$RPI_slp
TT_slp <- rstan::extract(stan.fit, pars = "TT_slp")$TT_slp
#--------------------------------------------------
# Convergence diagnostics
#--------------------------------------------------
summary(stan.fit)$summary[, "Rhat"]
summary(stan.fit)$summary[, "n_eff"]
neff <- summary(stan.fit)$summary[, "n_eff"]
if (any(neff < 1000, na.rm = TRUE)) {
  print(neff[neff < 1000])
} else {
  print("All parameters have n_eff >= 500")
}




#install.packages("shinystan")
#install.packages("shinystan")
#library(shinystan)

#launch_shinystan(stan.fit)



#--------------------------------------------------
# Traceplots
#--------------------------------------------------

png(here(dir.figs,"RPI-int_trace.png"), width = 4000, height = 2600, res = 300)
traceplot(stan.fit, pars = "RPI_int")
dev.off()

png(here(dir.figs,"RPI-slp_trace.png"), width = 4000, height = 2600, res = 300)
traceplot(stan.fit, pars = "RPI_slp")
dev.off()

png(here(dir.figs,"TT-int_trace.png"), width = 4000, height = 2600, res = 300)
traceplot(stan.fit, pars = "TT_int")
dev.off()

png(here(dir.figs,"TT-slp_trace.png"), width = 4000, height = 2600, res = 300)
traceplot(stan.fit, pars = "TT_slp")
dev.off()

png(here(dir.figs,"Sigma_trace.png"), width = 4000, height = 2600, res = 300)
traceplot(stan.fit, pars = "sigma_CE")
dev.off()


#--------------------------------------------------
# CE vs Pred CE by year
#--------------------------------------------------
library(ggplot2)
library(dplyr)
library(tidyr)
library(ggh4x)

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
    values_to = "Pred_CE"
  )

plot_data <- CE_long %>%
  left_join(Pred_long, by = c("year", "jdate")) %>%
  left_join(CPUE_long, by = c("year", "jdate"))

fit <- ggplot(plot_data, aes(x = as.numeric(jdate))) +
  geom_col(aes(y = CE),
           fill = "grey70",
           width = 1) +
  geom_line(aes(y = Pred_CE, colour = "Pred CE"),
            linewidth = 1) +
  #geom_line(aes(y = CPUE * 6000, colour = "Scaled CPUE"),
      #      linewidth = 1) +
  scale_color_manual(
    name = "",
    values = c(
      "Pred CE" = "red",
      "Scaled CPUE" = "blue"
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

ggsave(filename = here(dir.figs,paste0("fit_noCPUE_",version,".png")),
       plot = fit,
       width = 30,
       height = 24,
       dpi = 300)



#--------------------------------------------------
# Caterpillar plots for coastwide parameters
#--------------------------------------------------

RPI_int <- as.matrix(pars$RPI_int)
RPI_slp <- as.matrix(pars$RPI_slp)
Regression_dat <- as.matrix(Regression_dat)


RPI_pred <- matrix(
  RPI_int,
  nrow = nrow(RPI_slp),
  ncol = ncol(Regression_dat)
) +
  RPI_slp %*% Regression_dat


RPI_summary <- data.frame(
  year = as.numeric(colnames(Regression_dat)),
  median = apply(RPI_pred, 2, median),
  lower = apply(RPI_pred, 2, quantile, probs = 0.025),
  upper = apply(RPI_pred, 2, quantile, probs = 0.975)
)

RPI_plot <- ggplot(RPI_summary, aes(x = year, y = median)) +
  geom_errorbar(
    aes(ymin = lower, ymax = upper),
    width = 0.15,
    linewidth = 0.8
  ) +
  geom_point(size = 3, colour="blue") +
  scale_x_continuous(
    breaks = fit.years[seq(1, length(fit.years), by = 5)]
  ) +
  theme_bw() +
  theme(
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    axis.text.x = element_text(size = 16, colour = "black"),
    axis.text.y = element_text(size = 16, colour = "black"),
    axis.title = element_text(size = 20, colour = "black")
  ) +
  labs(
    x = "Year",
    y = "RPI"
  )

ggsave(
  filename = here(dir.figs, "RPI_caterpillar.png"),
  plot = RPI_plot,
  width = 12,
  height =8,
  dpi = 300
)



##  TT

TT_int <- as.matrix(pars$TT_int)
TT_slp <- as.matrix(pars$TT_slp)
Regression_dat <- as.matrix(Regression_dat)


TT_pred <- matrix(
  TT_int,
  nrow = nrow(TT_slp),
  ncol = ncol(Regression_dat)
) +
  TT_slp %*% Regression_dat


TT_summary <- data.frame(
  year = as.numeric(colnames(Regression_dat)),
  median = apply(TT_pred, 2, median),
  lower = apply(TT_pred, 2, quantile, probs = 0.025),
  upper = apply(TT_pred, 2, quantile, probs = 0.975)
)

TT_plot <- ggplot(TT_summary, aes(x = year, y = median)) +
  geom_errorbar(
    aes(ymin = lower, ymax = upper),
    width = 0.15,
    linewidth = 0.8
  ) +
  geom_point(size = 3, colour = "blue") +
  scale_x_continuous(
    breaks = fit.years[seq(1, length(fit.years), by = 5)]
  ) +
  theme_bw() +
  theme(
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    axis.text.x = element_text(size = 16, colour = "black"),
    axis.text.y = element_text(size = 16, colour = "black"),
    axis.title = element_text(size = 20, colour = "black")
  ) +
  labs(
    x = "Year",
    y = "TT"
  )

ggsave(
  filename = here(dir.figs, "TT_caterpillar.png"),
  plot = TT_plot,
  width = 12,
  height = 8,
  dpi = 300
)


## Sigma

Sigma_summary <- data.frame(
  year = fit.years,
  median = apply(pars$sigma_CE, 2, median),
  lower = apply(pars$sigma_CE, 2, quantile, probs = 0.025),
  upper = apply(pars$sigma_CE, 2, quantile, probs = 0.975)
)

Sigma_plot <- ggplot(Sigma_summary, aes(x = year, y = median)) +
  geom_errorbar(
    aes(ymin = lower, ymax = upper),
    width = 0.15,
    linewidth = 0.8
  ) +
  geom_point(size = 3, colour="blue") +
  scale_x_continuous(
    breaks = fit.years[seq(1, length(fit.years), by = 5)]
  ) +
  theme_bw() +
  theme(
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    axis.text.x = element_text(size = 16, colour = "black"),
    axis.text.y = element_text(size = 16, colour = "black"),
    axis.title = element_text(size = 20, colour = "black")
  ) +
  labs(
    x = "Year",
    y = "Sigma"
  )

ggsave(
  filename = here(dir.figs, "Sigma_caterpillar.png"),
  plot = Sigma_plot,
  width = 12,
  height =8,
  dpi = 300
)


###### Plot for parameter effects

library(ggplot2)
library(dplyr)
library(tidyr)

RPI_slp_long <- as.data.frame(RPI_slp) %>%
  pivot_longer(
    cols = everything(),
    names_to = "Variable",
    values_to = "Estimate"
  ) %>%
  mutate(Parameter = "RPI")

TT_slp_long <- as.data.frame(TT_slp) %>%
  pivot_longer(
    cols = everything(),
    names_to = "Variable",
    values_to = "Estimate"
  ) %>%
  mutate(Parameter = "TT")

slp_long <- bind_rows(RPI_slp_long, TT_slp_long)


# Rename variables
slp_long$Variable <- factor(
  slp_long$Variable,
  levels = c("V1", "V2", "V3", "V4", "V5"),
  labels = c(
    "Sea Surface Temperature",
    "East Wind",
    "North Wind",
    "Proportion Ocean Age 2",
    "Freshwater Discharge"
  )
)


# Summarize for plot
slp_summary <- slp_long %>%
  group_by(Parameter, Variable) %>%
  summarise(
    Median = median(Estimate, na.rm = TRUE),
    Density = {
      d <- density(Estimate, na.rm = TRUE)
      approx(d$x, d$y, xout = median(Estimate, na.rm = TRUE))$y
    },
    .groups = "drop"
  )


# Plot
effect_plot <- ggplot(slp_long, aes(x = Estimate)) +
  geom_density(color = "black", linewidth = 1) +
  geom_vline(xintercept = 0, linetype = "dashed", linewidth = 1, color = "blue") +
  geom_point(
    data = slp_summary,
    aes(x = Median, y = Density),
    color = "red",
    size = 5,
    inherit.aes = FALSE
  ) +
  ggh4x::facet_grid2(
    Variable ~ Parameter,
    scales = "free",
    independent = "all"
  ) +
  labs(x = "Posterior Estimate", y = "Probability Density") +
  theme_bw() +
  theme(
    panel.grid = element_blank(),
    strip.background = element_blank(),
    strip.text = element_text(color = "black", size = 16),
    axis.text = element_text(color = "black", size = 16),
    axis.title = element_text(color = "black", size = 20)
  )

ggsave(
  filename = here(dir.figs, "Effect Density.png"),
  plot = effect_plot,
  width = 12,
  height =16,
  dpi = 300
)


###partial effects two panels

# Calculate posterior medians and 95% credible intervals
slp_summary <- slp_long %>%
  group_by(Parameter, Variable) %>%
  summarise(
    Median = median(Estimate, na.rm = TRUE),
    Lower = quantile(Estimate, 0.025, na.rm = TRUE),
    Upper = quantile(Estimate, 0.975, na.rm = TRUE),
    .groups = "drop"
  )

# Plot 
effect_size <- ggplot(slp_summary, aes(x = Median, y = Variable)) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "blue",linewidth = 1.2) +
  geom_errorbar(aes(xmin = Lower, xmax = Upper), orientation = "y", width = 0.2, nlinewidth = 0.8) +
  geom_point(color = "red", size = 3) +
  ggh4x::facet_grid2(. ~ Parameter, scales = "free_x", independent = "x")+
  labs(
    x = "Posterior Estimate",
    y = "Predictor"
  ) +
  theme_bw() +
  theme(
    panel.grid = element_blank(),
    panel.spacing.x = unit(1, "cm"),
    strip.background = element_blank(),
    strip.text.x = element_text(color = "black", size = 20),
    axis.text.x = element_text(color = "black", size = 14),
    axis.text.y = element_text(color = "black",size = 14),
    axis.title = element_text(color = "black",size = 20),
    panel.border = element_rect(color = "black",fill = NA))

ggsave(
  filename = here(dir.figs, "Effect Size.png"),
  plot = effect_size,
  width = 12,
  height =12,
  dpi = 300
)




#####Predicted values for covariates

library(rstan)
library(dplyr)
library(tidyr)
library(ggplot2)
library(ggh4x)

post <- rstan::extract(stan.fit,pars = c("RPI_int", "RPI_slp", "TT_int", "TT_slp"))

predictor_names <- c(
  "Sea Surface Temperature",
  "East Wind",
  "North Wind",
  "Proportion Ocean Age 2",
  "Freshwater Discharge"
)

n_pred <- length(predictor_names)
n_draws <- length(post$RPI_int)

#Predict values across range, including mean and 95% range
pred_list <- list()
for (j in 1:n_pred) {
  x_values <- seq(-2.5, 2.5, length.out = 100)
  for (x in x_values) {
    RPI_pred <- post$RPI_int
    TT_pred  <- post$TT_int
    for (k in 1:n_pred) {
      x_k <- ifelse(k == j, x, 0)
      RPI_pred <- RPI_pred +
        post$RPI_slp[, k] * x_k
      TT_pred <- TT_pred +
        post$TT_slp[, k] * x_k
    }
    RPI_pred_original <- RPI_pred
    pred_list[[length(pred_list) + 1]] <- data.frame(
      Predictor = predictor_names[j],
      Predictor_value = x,
      Parameter = "RPI",
      Median = median(RPI_pred_original),
      Lower = quantile(RPI_pred_original, 0.025),
      Upper = quantile(RPI_pred_original, 0.975)
    )
    pred_list[[length(pred_list) + 1]] <- data.frame(
      Predictor = predictor_names[j],
      Predictor_value = x,
      Parameter = "TT",
      Median = median(TT_pred),
      Lower = quantile(TT_pred, 0.025),
      Upper = quantile(TT_pred, 0.975)
    )
  }
}

# Combine predictions
pred_data <- bind_rows(pred_list)

pred_data$Predictor <- factor(pred_data$Predictor,levels = predictor_names)
pred_data$Parameter <- factor(pred_data$Parameter,levels = c("RPI", "TT"))

#####Plot

Predict_plot <- ggplot(pred_data,aes(x = Predictor_value, y = Median)) +
  # 95% credible intervals
  geom_ribbon(
    aes(ymin = Lower, ymax = Upper),
    fill = "royalblue",
    alpha = 0.5
  ) +
  geom_line(color = "black", linewidth = 1) +
  ggh4x::facet_grid2(
    Predictor ~ Parameter,
    scales = "free",
    independent = "all",
    axes = "margins"
  ) +
  labs(
    x = "Standardized Predictor Value",
    y = "Predicted Value"
  ) +
  theme_bw() +
  theme(
    panel.grid = element_blank(),
    strip.background = element_blank(),
    strip.text.x = element_text(color = "black", size = 16),
    strip.text.y = element_text(color = "black", size = 16),
    axis.text = element_text(color = "black", size = 14),
    axis.title = element_text(color = "black", size = 20),
    panel.border = element_rect(color = "black", fill = NA),
    panel.spacing.x = unit(1.5, "cm"),
    panel.spacing.y = unit(0.5, "cm"))

ggsave(
  filename = here(dir.figs, "Predicted Parameters.png"),
  plot = Predict_plot,
  width = 12,
  height =16,
  dpi = 300
)
