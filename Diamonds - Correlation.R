library(tidyverse)
library(ggplot2)
library(GGally)
library(ggcorrplot)

# Diamonds
diamonds <- diamonds
summary(diamonds)

ggplot(diamonds, aes(price, fill = cut)) + geom_histogram(bins = 8) + facet_wrap(vars(cut))
ggplot(diamonds, aes(price, fill = color)) + geom_histogram(bins = 8) + facet_wrap(vars(color))
ggplot(diamonds, aes(price, fill = clarity)) + geom_histogram(bins = 8) + facet_wrap(vars(clarity))

num_diamonds <- diamonds[, sapply(diamonds, is.numeric)]
corr <- round(cor(num_diamonds), 2)
p.mat <- cor_pmat(num_diamonds)
ggcorrplot(corr,
           hc.order = TRUE,
           type = "lower",
           outline.col = "black",
           colors = c("pink", "white", "violet"),
           lab = TRUE,
           p.mat = p.mat)

ggpairs(num_diamonds, 
        columns = 1:3,
        aes(color = diamonds$cut, alpha = .1),
        #upper = list(continuous = "smooth"),
        #diag = list(continuous = "blankDiag"),
        lower = list(continuous = "smooth"))

ggplot(diamonds, aes(carat, price, color = cut, alpha = .5)) + 
  geom_point(shape = 5, position = "jitter", show.legend = F) + 
  geom_smooth(method = "lm", se = F, show.legend = F) + 
  facet_wrap(~cut) + 
  theme_minimal() +
  labs(
    title = "Diamond Prices Based on Carat and Cut Quality",
    x = "Carat Size",
    y = "Price (USD)"
    )

ggplot(diamonds, aes(carat, price, color = cut)) +
  geom_point(shape = 1, alpha = .5) +
  theme_minimal() +
  geom_smooth(method = "lm", se = F) +
  labs(
    title = "Diamond Prices Based on Carat Size",
    x = "Carat Size",
    y = "Price (USD)",
    color = "Cut Quality"
  ) + coord_cartesian(ylim = c(0, 20000))

ggplot(diamonds, aes(carat, x)) + geom_point() +
  geom_smooth(method = "lm", se = F)
ggplot(diamonds, aes(carat, y)) + geom_point() +
  geom_smooth(method = "lm", se = F)
ggplot(diamonds, aes(carat, z)) + geom_point() +
  geom_smooth(method = "lm", se = F)

cor(diamonds$price, diamonds$carat)
mdl_price_vs_carat <- lm(price ~ carat, diamonds)
summary(mdl_price_vs_carat)
explanatory_data <- tibble(carat = 2:7)
prediction_data <- explanatory_data %>% 
  mutate(
    price = predict(mdl_price_vs_carat, explanatory_data)
  )

ggplot(diamonds, aes(carat, price)) +
  geom_point(shape = 1, alpha = .5) +
  theme_minimal() +
  geom_smooth(method = "lm", se = F) +
  geom_point(data = prediction_data,
             color = "Red",
             size = 5)

mdl_multiple_var <- lm(price ~ carat + cut + clarity + color + 0, diamonds)
summary(mdl_multiple_var)

