library(VGAM)
library(dplyr)
library(sentimentr)

feature_engineer <- function(dt) {
  # Make stars a factor
  dt$stars <- ordered(dt$stars, levels = c(1, 2, 3, 4, 5))

  # Sentiment metrics
  dt <- dt %>%
    mutate(
      # Compute the sentiment object
      sent_obj = sentiment_by(review.text),
      # Extract the 3 columns into your dataframe
      word_count = sent_obj$word_count,
      ave_sentiment = sent_obj$ave_sentiment,
      sd_sentiment = coalesce(sent_obj$sd, 0)
    ) %>%
    # Remove the temporary object column
    select(-sent_obj)
  dt$word_count <- scale(dt$word_count)[,1]
  
  # Make the various date fields
  dt$date <- as.Date(sub(".*\\bon\\s+", "", dt$date), format = "%B %d, %Y")
  dt$year <- as.numeric(format(dt$date, "%Y"))
  dt$month <- as.numeric(format(dt$date, "%m"))

  # Change the NAs to 0
  dt$helpful[is.na(dt$helpful)] <- 0
  dt$hardcover[is.na(dt$hardcover)] <- FALSE
  dt
}

casellaberger <- function(test, train, incl_train_rmse = FALSE) {
  # Feature Engineering
  train <- feature_engineer(train)
  test <- feature_engineer(test)
  # Store the categories of the response
  star_cats <- levels(train$stars)

  # Fit model on Train
  # I get some warnings that I am pushing some values to 0 or 1, but I am 
  # choosing to ignore those for now ¯\_(ツ)_/¯
  mod <- suppressWarnings(vglm(stars ~
    year + month + hardcover + 
      (verified * helpful * word_count * ave_sentiment * sd_sentiment), 
    acat(parallel=T, reverse=T), data = train)
  )

  # Get preds on test data. This returns a 5x1 vector of probs for each category
  pred_probs <- predict(mod, newdata = test, type = "response")
  # Find which category is most likely
  yhat <- as.numeric(star_cats[max.col(pred_probs)])
  test_rmse <- 1/nrow(test) * sum((yhat - as.numeric(test$stars))^2)

  # For report purposes only, will be ignored when Dr. Berret runs
  # Get the training RMSE if requested
  if (incl_train_rmse) {
    train_pred_probs <- predict(mod, newdata = train, type = "response")
    train_yhat <- as.numeric(star_cats[max.col(train_pred_probs)])
    train_rmse <- 1/nrow(train) * sum((train_yhat - as.numeric(train$stars))^2)
    return(list(train_rmse = train_rmse, test_rmse = test_rmse))
  }
  test_rmse
}