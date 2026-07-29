# Load libraries
library(nflfastR)
library(dplyr)
library(randomForest)
library(caret)

# 1. Load play-by-play data (example: 2022 season)
pbp <- load_pbp(2022)
pbp2 <- pbp %>%
# 2. Filter only standard offensive plays (pass/run)
plays <- pbp %>%
  filter(!is.na(play_type)) %>%
  filter(play_type %in% c("pass", "run")) %>%
  select(play_type, down, ydstogo, qtr, yardline_100, half_seconds_remaining,
         posteam, defteam, score_differential, goal_to_go, shotgun,
         no_huddle)

# 3. Convert categorical variables to factors
plays$play_type <- factor(plays$play_type)
plays$goal_to_go <- factor(plays$goal_to_go)
plays$shotgun <- factor(plays$shotgun)
plays$no_huddle <- factor(plays$no_huddle)
plays$posteam <- factor(plays$posteam)
plays$defteam <- factor(plays$defteam)

# 4. Split into training (70%) and testing (30%) sets
set.seed(123)
train_index <- createDataPartition(plays$play_type, p = 0.7, list = FALSE)
train_data <- plays[train_index, ]
test_data <- plays[-train_index, ]
train_data <- train_data %>% drop_na()
test_data  <- test_data %>% drop_na()

# 5. Train a Random Forest model
set.seed(123)
rf_model <- randomForest(play_type ~ ., data = train_data, 
                         ntree = 200, mtry = 4, importance = TRUE)

# 6. Evaluate model
pred <- predict(rf_model, test_data)
conf_mat <- table(Predicted = pred, Actual = test_data$play_type)
accuracy <- mean(pred == test_data$play_type)

cat("Accuracy:", round(accuracy, 3), "\n")
cat("Confusion Matrix:\n")
print(conf_mat)

# 7. Feature importance
cat("\nFeature Importance:\n")
print(importance(rf_model))
varImpPlot(rf_model)
