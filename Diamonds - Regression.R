# Diamonds - Regression
library(tidyverse)
library(ggplot2)
library(broom)
library(ggfortify)

diamonds <- diamonds %>% 
  select(carat, cut, color, clarity, depth, price)

# Carat
ggplot(diamonds, aes(log(carat), log(price), color = clarity)) + 
  geom_point(size = .5, alpha = .5, shape = 1, show.legend = F) + 
  facet_wrap(~clarity) + 
  geom_smooth(method = "lm", se = F, color = "red") +
  theme_bw() + 
  labs(
    title = "The Relationship Between a Diamond's Price and Carat Size",
    subtitle = "Faceted by Clarity",
    x = "Carat",
    y = "Price (USD)"
  )

# SI2 - choosing one clarity type to narrow down 
SI2 <- diamonds %>% 
  select(price, clarity, carat) %>% 
  filter(clarity == "SI2")

ggplot(SI2, aes(log(carat), log(price), color = clarity)) + 
  geom_point(size = .5, alpha = .5, shape = 1, show.legend = F) + 
  geom_smooth(method = "lm", se = F, color = "red") +
  theme_bw() +
  labs(
    title = "The Relationship Between a SI2 Diamond's Price and Carat Size",
    subtitle = "Diamonds Dataset from ggplot2"
  )

SI2_price_vs_clarity <- lm(log(price) ~ log(carat), SI2)
summary(SI2_price_vs_clarity)

# Making Predictions
SI2_explanatory_data <- tibble(carat = 1:10)
SI2_prediction_data <- SI2_explanatory_data %>% 
  mutate(
    price = predict(SI2_price_vs_clarity, SI2_explanatory_data)
  )

ggplot(SI2, aes(log(carat), log(price), color = clarity)) + 
  geom_point(size = .5, alpha = .5, shape = 1, show.legend = F) + 
  geom_smooth(method = "lm", se = F, color = "red") +
  theme_bw() +
  geom_point(data = SI2_prediction_data, 
             aes(log(carat), price), color = "green", size = 2) +
  labs(
    title = "Forecasting SI2 Diamond Prices Based on Carat Size",
    subtitle = "Diamonds Dataset from ggplot2"
  )

# Visualizing model fit
autoplot(SI2_price_vs_clarity, which = 1:3, size = .5, alpha = .5, nrows = 3, ncol = 1)

# Predictions Q&A:
  # How much would a diamonds of SI2 clarity cost if it were 3 carats?
SI2_3Carats <- tibble(
  carat = 3
)
exp(predict(SI2_price_vs_clarity, SI2_3Carats))
# The output estimates the diamond to cost around $27173.84. 
# This is contradictory to similar diamonds in the original data set. 
# That means carat size is not the only determining factor of diamond prices. 
# We need to investigate other variables and improve our model.

combined_mdl <- lm(log(price) ~ log(carat) + cut + clarity + color, diamonds)
summary(combined_mdl)

autoplot(combined_mdl, which = 1:3, size = .5, alpha = .2, nrows = 3, ncol = 1)

predictingPrice <- tibble(
  carat = 5,
  cut = "Fair",
  clarity = "I1",
  color = "J"
)

exp(predict(combined_mdl, 
            predictingPrice, 
            interval = "confidence", 
            level = 0.95))

# Ok. All predictions are overpricing things.
       
