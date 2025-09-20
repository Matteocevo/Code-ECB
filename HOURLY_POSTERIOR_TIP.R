library(progress)



# Prepare an empty list to store the plots.
plot_list <- vector("list", 24)

# Initialize the progress bar for 24 iterations.
pb <- progress_bar$new(
  total = 24,
  format = "  Processing [:bar] :percent eta: :eta",
  clear = FALSE,
  width = 60
)
hpt <- smalldf[,c(1,3,4)]
for (i in 0:23) {
  # Subset data for the current hour.
  hpt_temp <- hpt[hpt$hour == i, ]
  
  # Aggregate the data by pickup location.
  agg_df <- hpt_temp %>%
    group_by(PULocationID) %>%
    summarise(successes = sum(TIP_01 == 1),
              total = n())
  
  agg_model <- glm(cbind(successes, total - successes) ~ factor(PULocationID),
                   data = agg_df, family = binomial())
  
  pred_link <- predict(agg_model, newdata = agg_df, type = "link", se.fit = TRUE)
  alpha <- 0.05
  z <- qnorm(1 - alpha/2)  # approximately 1.96 for 95% CI
  
  # Calculate the lower and upper bounds on the link scale and transform back
  agg_df <- agg_df %>%
    mutate(
      fit_link  = pred_link$fit,
      se_link   = pred_link$se.fit,
      lower_link = fit_link - z * se_link,
      upper_link = fit_link + z * se_link,
      predicted_prob = plogis(fit_link),
      lower_ci  = plogis(lower_link),
      upper_ci  = plogis(upper_link)
    )
  
  geo <- nyc_map_geo
  
  # Join the aggregated predictions to the geo data (adjust column names as needed)
  geo <- left_join(geo, agg_df, by = c("location_id" = "PULocationID"))
  
  
  library(ggplot2)
  
  # Set the midpoint to the mean predicted probability for a diverging scale.
  mid_val <- mean(geo$predicted_prob, na.rm = TRUE)
  
  plot_list[[i+1]] <- ggplot(geo) +
    geom_sf(aes(fill = predicted_prob)) +
    scale_fill_gradient2(
      low = "red",      # Lower probabilities
      mid = "white",    # Mid-range probabilities
      high = "green",   # Higher probabilities
      midpoint = mid_val,
      name = "Tip Probability"
    ) +
    labs(title = paste("Predicted Tip Probability by Pickup Location (", i, ":00)")) +
    theme_minimal()
  
  
  pb$tick()
}


install.packages("magick")
library(magick)
img_list <- lapply(plot_list, function(p) {
  tmpfile <- tempfile(fileext = ".png")
  ggsave(filename = tmpfile, plot = p, width = 8, height = 6)
  image_read(tmpfile)
})
animation <- image_animate(image_join(img_list), fps = 1)
image_write(animation, "predicted_tip_probability_animation.gif")


#BY BOROUGH ----

hpt <- smalldf[,c(1,3,4,5)]
plot_list_borough <- vector("list", 24)

# Set up a progress bar for 24 iterations.
pb <- progress_bar$new(
  total = 24,
  format = "  Processing [:bar] :percent eta: :eta",
  clear = FALSE,
  width = 60
)

for (i in 0:23) {
  
  # Subset the data for the current hour.
  hpt_temp <- hpt[hpt$hour == i, ]
  
  # Fit the logistic regression model using pickup_borough.
  model <- glm(TIP_01 ~ pickup_borough, 
               data = hpt_temp, 
               family = binomial())
  
  # Obtain predictions on the link scale along with standard errors.
  pred_link <- predict(model, newdata = hpt_temp, type = "link", se.fit = TRUE)
  
  # Transform predictions to the probability scale.
  hpt_temp <- hpt_temp %>%
    mutate(predicted_prob = plogis(pred_link$fit))
  
  # Since all observations in the same borough receive the same fitted value,
  # aggregate by borough.
  agg_pred <- hpt_temp %>%
    group_by(pickup_borough) %>%
    summarise(predicted_prob = first(predicted_prob)) %>%
    ungroup()
  
  # Join the aggregated predictions to your geographic data.
  # Here, we assume nyc_map_geo has a column "borough" that matches pickup_borough.
  geo_hour <- left_join(nyc_map_geo, agg_pred, by = c("borough" = "pickup_borough"))
  
  # Calculate the midpoint for the diverging color scale.
  mid_val <- mean(geo_hour$predicted_prob, na.rm = TRUE)
  
  # Build the plot.
  plot_list_borough[[i + 1]] <- ggplot(geo_hour) +
    geom_sf(aes(fill = predicted_prob)) +
    scale_fill_gradient2(
      low = "red",      # Lower predicted probabilities are red.
      mid = "white",    # Mid-range is white.
      high = "green",   # Higher predicted probabilities are green.
      midpoint = mid_val,
      name = "Tip Probability"
    ) +
    labs(title = paste("Predicted Tip Probability by Borough (", i, ":00)", sep = "")) +
    theme_minimal()
  
  pb$tick()
}

img_list_borough <- lapply(plot_list_borough, function(p) {
  tmpfile <- tempfile(fileext = ".png")
  ggsave(filename = tmpfile, plot = p, width = 8, height = 6)
  image_read(tmpfile)
})
animation_borough <- image_animate(image_join(img_list_borough), fps = 1)
image_write(animation_borough, "predicted_tip_probability_animation_borough.gif")





rm(link_fit_pass,link_lower_pass,link_se_pass,link_upper_pass)
rm(lower_ci_pass,predicted_prob_pass,upper_ci_pass)









