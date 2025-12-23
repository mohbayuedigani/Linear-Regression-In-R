# TITLE: Impact of Order Type and Proximity on Actual Delivery Time
# DATASET: sales.csv (March 2018)
# SAMPLE: n=1000, Seed=123
# MODEL: Linear Regression (DV: actual_delivery_time | IV: order_type, same_region)

# Load necessary libraries
library(tidyverse)

# Select a random sample of 1000 rows from the dataset sales.csv, using my student ID number as the seed.
id = 123
set.seed(id)
sales <- read_csv("sales.csv")
sales_sample <- sales |> slice_sample(n = 1000)

# Display the summary of the dataset
summary(sales_sample)

# Display the glimpse of the dataset
glimpse(sales_sample)

# Change order_type & same_region from <dbl> to <fct>
sales_sample_new <- sales_sample %>%
  mutate(
    order_type_new = factor(ifelse(order_type == 2, 1, 0), levels = c(0, 1), labels = c("First-party", "Third-party")),
    same_region_new = factor(same_region, levels = c(1, 0), labels = c("Same Region", "Different Region"))
  )
  
# Select order_type & same_region as independent variables and actual_delivery_time as dependent variable
sales_sample_selected <- sales_sample_new[, c("actual_delivery_time", "order_type_new", "same_region_new")]

# Remove any rows with missing values 
sales_sample_clean <- na.omit(sales_sample_selected)
summary(sales_sample_clean)

# Summarise actual delivery time by order type and region
sales_sample_clean %>%
  group_by(order_type_new, same_region_new) %>%
  summarise(
    avg_delivery = mean(actual_delivery_time, na.rm = TRUE),
    count = n()
  )

# Create Scatter Plot of Order Type vs Delivery Time
ggplot(sales_sample_clean, aes(x = order_type_new, y = actual_delivery_time, color = same_region_new)) +
  geom_jitter(alpha = 0.3, width = 0.2) +
  stat_summary(fun = mean, geom = "crossbar", width = 0.4, fatten = 2, color = "black", aes(group = interaction(order_type_new, same_region_new))) +
  geom_smooth(method = "lm", se = FALSE, aes(group = 1), color = "grey40") +
  labs(
    title = "Scatter Plot of Order Type vs Delivery Time with Group Means",
    x = "Order Type",
    y = "Actual Delivery Time (days)",
    color = "Region"
  ) +
  theme_minimal() +
  theme(plot.title = element_text(size = 10))

# Fit the linear regression model
model <- lm(actual_delivery_time ~ order_type_new + same_region_new, data = sales_sample_clean)

# Display the summary of the model
summary(model)

# Numeric version of predictors for correlation
sales_sample_corr <- sales_sample_clean %>%
  mutate(order_type_new = as.numeric(order_type_new),
         same_region_new = as.numeric(same_region_new))

# Correlation matrix
cor(sales_sample_corr %>% select(actual_delivery_time, order_type_new, same_region_new))

# Calculate correlation between order_type_new and same_region_new
correlation <- cor(sales_sample_corr$order_type_new, sales_sample_corr$same_region_new)

# Print the result
print(paste("Correlation between order_type_new and same_region_new:", round(correlation, 3)))

# Create a data frame for plotting
model_data <- data.frame(
  Fitted = fitted(model),
  Residuals = resid(model)
)

# Plot: Residuals vs. Fitted
ggplot(model_data, aes(x = Fitted, y = Residuals)) +
  geom_point(alpha = 0.4) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "red") +
  labs(
    title = "Residuals vs. Fitted Plot",
    x = "Fitted Plot",
    y = "Residuals"
  ) +
  theme_minimal()
