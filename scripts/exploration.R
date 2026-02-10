library(tidyverse)
library(here)
library(naniar)
library(janitor)
library(skimr)
library(performance)
library(emmeans)
cuckoo <- read_csv(here("data", "cuckoo.csv"))
head(cuckoo)

ggplot(cuckoo, aes(x = Mass, y = Beg, colour = Species)) + 
  geom_point(size = 3, alpha = 0.6) +
  scale_colour_manual(values = c("darkorange", "steelblue")) +
  labs(x = "Nestling mass (g)", 
       y = "Begging calls per 6 seconds") +
  theme_minimal()

#trying a linear model

cuckoo_lm <- lm(Beg ~ Mass * Species, data = cuckoo)

summary(cuckoo_lm)
check_model(cuckoo_lm, detrend = FALSE)
#residuals are off, there is an issue with linearity
#lack of homogenity

#fitting a poisson glm
#additive model
cuckoo_glm_add <- glm(Beg ~ Mass + Species, 
                      data = cuckoo, 
                      family = poisson(link = "log"))

summary(cuckoo_glm_add)
#predictions on a the response scale

predictions_poisson <- emmeans(cuckoo_glm_add,
                               specs = ~ Mass + Species,
                               at = list(Mass = seq(0, 40, by = 5)),
                               type = "response") |>
  as_tibble()

ggplot(predictions_poisson, aes(x = Mass, y = rate, colour = Species)) +
  geom_line(linewidth = 1) +
  geom_point(data = cuckoo, aes(y = Beg), alpha = 0.5) +
  scale_colour_manual(values = c("darkorange", "steelblue")) +
  labs(x = "Nestling mass (g)", 
       y = "Begging calls per 6 seconds",
       title = "Poisson GLM: Additive model") +
  theme_minimal()
#no negative predictions
#variance increases with mean
#the exponential curve fits better
#model diagnostics
check_model(cuckoo_glm_add, 
            residual_type = "normal",
            detrend = FALSE)
#homogenity is still not great but normality has improved

#q-q plot
check_model(cuckoo_glm_add, 
            residual_type = "normal",
            detrend = FALSE,
            check = "qq")
#normal at either end but not normal in the middle of the data

#residuals vs fitted data
check_model(cuckoo_glm_add, 
            residual_type = "normal",
            detrend = FALSE,
            check = "homogeneity")
#line is not horizontal so there is heteroscedascity

#dispersion check
check_model(cuckoo_glm_add, 
            residual_type = "normal",
            detrend = FALSE,
            check = "overdispersion")
#abnormal dispersion
#manual dispersion calculation
dispersion_add <- cuckoo_glm_add$deviance / cuckoo_glm_add$df.residual
dispersion_add
#9.225

# performance model check
check_overdispersion(cuckoo_glm_add)
#overdispersion detected
#why variance is exceeded in Poisson 
# misspecified model that is missing key variables
# overdispersion
