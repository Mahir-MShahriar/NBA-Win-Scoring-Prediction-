#Dataset used: https://www.kaggle.com/datasets/wyattowalsh/basketball (game.csv file)
#Change working directory to the csv folder
setwd("C:/Users/ninja/Documents/Data 101/Homework3/csv")
df <- read.csv("game.csv")

#Basic function to understand the dataframe
head(df)
colnames(df)

df <- df[df$season_type == "Regular Season", ]
dim(df)

unique(df$season_id)


# Keep only relevant columns, taking away things like seasonid, teamidhome, teamabvs, and things like ftm,fta since % covers that.
df_clean <- df[, c("pts_home", "wl_home", "fg_pct_home", "fg3_pct_home", 
                   "dreb_home", "oreb_home", "blk_home", "ast_home",
                   "fg_pct_away", "fg3_pct_away", "dreb_away", 
                   "oreb_away", "blk_away", "ast_away",
                   "pts_away", "reb_home", "reb_away", "stl_home", "stl_away", "team_name_home")]

#No plus minus since that stat is basically predictive of who wins or loses.

# Remove NAs
df_clean <- na.omit(df_clean)

table(df_clean$wl_home)
prop.table(table(df_clean$wl_home)) #60% of home teams win

#Find correlations to points scored at home to the important cols.
cor(df_clean$pts_home, df_clean$fg_pct_home)
cor(df_clean$pts_home, df_clean$fg3_pct_home)
cor(df_clean$pts_home, df_clean$dreb_home)
cor(df_clean$pts_home, df_clean$oreb_home)
cor(df_clean$pts_home, df_clean$blk_home)
cor(df_clean$pts_home, df_clean$ast_home)
cor(df_clean$pts_home, df_clean$fg_pct_away)
cor(df_clean$pts_home, df_clean$fg3_pct_away)
cor(df_clean$pts_home, df_clean$dreb_away)
cor(df_clean$pts_home, df_clean$oreb_away)
cor(df_clean$pts_home, df_clean$blk_away)
cor(df_clean$pts_home, df_clean$ast_away)
cor(df_clean$pts_home, df_clean$pts_away)
cor(df_clean$pts_home, df_clean$reb_home)
cor(df_clean$pts_home, df_clean$reb_away)
cor(df_clean$pts_home, df_clean$stl_home)
cor(df_clean$pts_home, df_clean$stl_away)


#Final 4 features:
#fg_pct_home it has a 0.68 correlation, the more efficient you are with scoring the more home points you will have
#fg3_pct_home while it has a weaker score than some other features, how well you shoot the 3 point in the modern NBA is very important due to players such as Steph Curry.
#ast_home correlation of 0.61, reflects more points through better ball movement
#dreb_away -0.21 correlation, makes sense as when the away team gets a defensive rebound, there's less of a chance for a second chance point from the home team.

#Other possible features?/Interesting Findings:
#pts_away can be a tempo of the game thing so I am not sure
#blocks and steals do not matter as much as people think when it comes to how much you score at home.


set.seed(15)
sample_index <- sample(1:nrow(df_clean), 0.8 * nrow(df_clean))
train <- df_clean[sample_index, ]
test <- df_clean[-sample_index, ]

#####Task 1a Numerical Variable Linear Regression
lm_model <- lm(pts_home ~ fg_pct_home + ast_home + fg3_pct_home + dreb_away,
               data = train)
summary(lm_model)

#Test model
lm_pred <- predict(lm_model, test)

#Metrics of model
mse <- mean((test$pts_home - lm_pred)^2)
rmse <- sqrt(mse)
r2 <- 1 - sum((test$pts_home - lm_pred)^2) / sum((test$pts_home - mean(test$pts_home))^2)

print(mse)
print(rmse)
print(r2)

#####Task 1b Categorical Variable Decision Tree (rpart)

#Convert to factor
train$wl_home <- as.factor(train$wl_home)
test$wl_home <- as.factor(test$wl_home)

library(rpart)
tree_model <- rpart(wl_home ~ fg_pct_home + ast_home + fg3_pct_home + dreb_away,
                    data = train,
                    method = "class")

tree_pred <- predict(tree_model, test, type = "class")
accuracy <- mean(tree_pred == test$wl_home)
print(accuracy)

#Task 1 Interpretations
#RMSE of 8.94 means that on avereage the predictions are off by about 9 points
#R2 of 0.57 means the 4 features explain 57% of variance in pts_home
#Accuracy of 70.1% means the model correctly predicts win/loss 70% of the time, 
#which is better than randomly choosing (50%) and better than the home team win percentage of 60%

#####Task 2 Cross Validation
set.seed(1)

index <- sample(1:nrow(df_clean), 0.8 * nrow(df_clean))
train_cv <- df_clean[index, ]
valid_cv <- df_clean[-index, ]

model_cv <- lm(pts_home ~ fg_pct_home + ast_home + fg3_pct_home + dreb_away,
               data = train_cv)

pred_cv <- predict(model_cv, valid_cv)
cv1_mse <- mean((valid_cv$pts_home - pred_cv)^2)
cv1_rmse <- sqrt(cv1_mse)

print(cv1_mse)
print(cv1_rmse)

#Seed 2 CV
set.seed(2)

index <- sample(1:nrow(df_clean), 0.8 * nrow(df_clean))
train_cv <- df_clean[index, ]
valid_cv <- df_clean[-index, ]

model_cv <- lm(pts_home ~ fg_pct_home + ast_home + fg3_pct_home + dreb_away,
               data = train_cv)

pred_cv <- predict(model_cv, valid_cv)
cv2_mse <- mean((valid_cv$pts_home - pred_cv)^2)
cv2_rmse <- sqrt(cv2_mse)

print(cv2_mse)
print(cv2_rmse)

#Seed 3 CV
set.seed(3)

index <- sample(1:nrow(df_clean), 0.8 * nrow(df_clean))
train_cv <- df_clean[index, ]
valid_cv <- df_clean[-index, ]

model_cv <- lm(pts_home ~ fg_pct_home + ast_home + fg3_pct_home + dreb_away,
               data = train_cv)

pred_cv <- predict(model_cv, valid_cv)
cv3_mse <- mean((valid_cv$pts_home - pred_cv)^2)
cv3_rmse <- sqrt(cv3_mse)

print(cv3_mse)
print(cv3_rmse)

#Seed 4 CV
set.seed(4)

index <- sample(1:nrow(df_clean), 0.8 * nrow(df_clean))
train_cv <- df_clean[index, ]
valid_cv <- df_clean[-index, ]

model_cv <- lm(pts_home ~ fg_pct_home + ast_home + fg3_pct_home + dreb_away,
               data = train_cv)

pred_cv <- predict(model_cv, valid_cv)
cv4_mse <- mean((valid_cv$pts_home - pred_cv)^2)
cv4_rmse <- sqrt(cv4_mse)

print(cv4_mse)
print(cv4_rmse)

#MSE and RMSE seed 1:79.28 and 8.90
#MSE and RMSE seed 2:82.45 and 9.08
#MSE and RMSE seed 3:81.20 and 9.01
#MSE and RMSE seed 4:81.17 and 9.00

rmse_values <- c(8.90, 9.08, 9.01, 9.00)
sd(rmse_values)

#Interpretaions from linear model cross validation:
#The RMSE does varies from 8.90 to 9.08 
#The standard deviation is about .07 which implies the model is stable across random seeds. 
#The model is not over fitting since it is generalizing well due to its low SD

df_clean$wl_home <- as.factor(df_clean$wl_home)
#Crossvalidation for decision tree
set.seed(1)
index <- sample(1:nrow(df_clean), 0.8 * nrow(df_clean))
train_cv <- df_clean[index, ]
valid_cv <- df_clean[-index, ]

#Train the model
tree_cv <- rpart(wl_home ~ fg_pct_home + ast_home + fg3_pct_home + dreb_away,
                 data = train_cv,
                 method = "class")

#Evaluate validation error
pred_cv_tree <- predict(tree_cv, valid_cv, type = "class")
cv1_accuracy <- mean(pred_cv_tree == valid_cv$wl_home)
print(cv1_accuracy)

#Seed 2
set.seed(2)
index <- sample(1:nrow(df_clean), 0.8 * nrow(df_clean))
train_cv <- df_clean[index, ]
valid_cv <- df_clean[-index, ]

#Train the model
tree_cv <- rpart(wl_home ~ fg_pct_home + ast_home + fg3_pct_home + dreb_away,
                 data = train_cv,
                 method = "class")
#Evaluate validation error
pred_cv_tree <- predict(tree_cv, valid_cv, type = "class")
cv2_accuracy <- mean(pred_cv_tree == valid_cv$wl_home)
print(cv2_accuracy)

#Seed 3
set.seed(3)
index <- sample(1:nrow(df_clean), 0.8 * nrow(df_clean))
train_cv <- df_clean[index, ]
valid_cv <- df_clean[-index, ]

#Train the model
tree_cv <- rpart(wl_home ~ fg_pct_home + ast_home + fg3_pct_home + dreb_away,
                 data = train_cv,
                 method = "class")

#Evaluate validation error
pred_cv_tree <- predict(tree_cv, valid_cv, type = "class")
cv3_accuracy <- mean(pred_cv_tree == valid_cv$wl_home)
print(cv3_accuracy)

#Seed 4
set.seed(4)
index <- sample(1:nrow(df_clean), 0.8 * nrow(df_clean))
train_cv <- df_clean[index, ]
valid_cv <- df_clean[-index, ]

#Train the model
tree_cv <- rpart(wl_home ~ fg_pct_home + ast_home + fg3_pct_home + dreb_away,
                 data = train_cv,
                 method = "class")

#Evaluate validation error
pred_cv_tree <- predict(tree_cv, valid_cv, type = "class")
cv4_accuracy <- mean(pred_cv_tree == valid_cv$wl_home)
print(cv4_accuracy)

accuracy_values <- c(0.7013, 0.7152, 0.7037, 0.6979)
sd(accuracy_values)

#Conclusion Task 2:
#The standard deviation is about .0075 meaning that the accuracy of the model is mostly consistent across random seeding
#The range is from about 0.697 to 0.715
#This concludes similar to the linear model that the model does not overfit


#####Task 3 Define Derived Attributes

#Shooting difference aka how much better the home team shot better than the away team
df_clean$shoot_diff <- df_clean$fg_pct_home - df_clean$fg_pct_away

#Each team's average points at home using tapply 
team_avg_pts <- tapply(df_clean$pts_home, df_clean$team_name_home, mean)
df_clean$team_avg_pts_home <- team_avg_pts[df_clean$team_name_home]
head(df_clean[, c("fg_pct_home", "fg_pct_away", "shoot_diff", 
                  "team_name_home", "team_avg_pts_home")])
#Checks out since Bucks home average points is the same

set.seed(1)
index <- sample(1:nrow(df_clean), 0.8 * nrow(df_clean))
train_cv <- df_clean[index, ]
valid_cv <- df_clean[-index, ]

model_cv <- lm(pts_home ~ fg_pct_home + ast_home + fg3_pct_home + 
                 dreb_away + shoot_diff + team_avg_pts_home,
               data = train_cv)

pred_cv <- predict(model_cv, valid_cv)
cvderived1_mse <- mean((valid_cv$pts_home - pred_cv)^2)
cvderived1_rmse <- sqrt(cvderived1_mse)
print(cvderived1_mse)
print(cvderived1_rmse)

#Seed 2
set.seed(2)
index <- sample(1:nrow(df_clean), 0.8 * nrow(df_clean))
train_cv <- df_clean[index, ]
valid_cv <- df_clean[-index, ]

model_cv <- lm(pts_home ~ fg_pct_home + ast_home + fg3_pct_home + 
                 dreb_away + shoot_diff + team_avg_pts_home,
               data = train_cv)

pred_cv <- predict(model_cv, valid_cv)
cvderived2_mse <- mean((valid_cv$pts_home - pred_cv)^2)
cvderived2_rmse <- sqrt(cvderived2_mse)
print(cvderived2_mse)
print(cvderived2_rmse)

#Seed 3
set.seed(3)
index <- sample(1:nrow(df_clean), 0.8 * nrow(df_clean))
train_cv <- df_clean[index, ]
valid_cv <- df_clean[-index, ]

model_cv <- lm(pts_home ~ fg_pct_home + ast_home + fg3_pct_home + 
                 dreb_away + shoot_diff + team_avg_pts_home,
               data = train_cv)

pred_cv <- predict(model_cv, valid_cv)
cvderived3_mse <- mean((valid_cv$pts_home - pred_cv)^2)
cvderived3_rmse <- sqrt(cvderived3_mse)
print(cvderived3_mse)
print(cvderived3_rmse)

#Seed 4
set.seed(4)
index <- sample(1:nrow(df_clean), 0.8 * nrow(df_clean))
train_cv <- df_clean[index, ]
valid_cv <- df_clean[-index, ]

model_cv <- lm(pts_home ~ fg_pct_home + ast_home + fg3_pct_home + 
                 dreb_away + shoot_diff + team_avg_pts_home,
               data = train_cv)

pred_cv <- predict(model_cv, valid_cv)
cvderived4_mse <- mean((valid_cv$pts_home - pred_cv)^2)
cvderived4_rmse <- sqrt(cvderived4_mse)
print(cvderived4_mse)
print(cvderived4_rmse)

##Decision Trees with derived attb
set.seed(1)
index <- sample(1:nrow(df_clean), 0.8 * nrow(df_clean))
train_cv <- df_clean[index, ]
valid_cv <- df_clean[-index, ]

tree_cv <- rpart(wl_home ~ fg_pct_home + ast_home + fg3_pct_home + 
                   dreb_away + shoot_diff + team_avg_pts_home,
                 data = train_cv,
                 method = "class")

pred_cv_tree <- predict(tree_cv, valid_cv, type = "class")
cvtree_derived1 <- mean(pred_cv_tree == valid_cv$wl_home)
print(cvtree_derived1)

#Seed 2
set.seed(2)
index <- sample(1:nrow(df_clean), 0.8 * nrow(df_clean))
train_cv <- df_clean[index, ]
valid_cv <- df_clean[-index, ]

tree_cv <- rpart(wl_home ~ fg_pct_home + ast_home + fg3_pct_home + 
                   dreb_away + shoot_diff + team_avg_pts_home,
                 data = train_cv,
                 method = "class")

pred_cv_tree <- predict(tree_cv, valid_cv, type = "class")
cvtree_derived2 <- mean(pred_cv_tree == valid_cv$wl_home)
print(cvtree_derived2)

#Seed 3
set.seed(3)
index <- sample(1:nrow(df_clean), 0.8 * nrow(df_clean))
train_cv <- df_clean[index, ]
valid_cv <- df_clean[-index, ]

tree_cv <- rpart(wl_home ~ fg_pct_home + ast_home + fg3_pct_home + 
                   dreb_away + shoot_diff + team_avg_pts_home,
                 data = train_cv,
                 method = "class")

pred_cv_tree <- predict(tree_cv, valid_cv, type = "class")
cvtree_derived3 <- mean(pred_cv_tree == valid_cv$wl_home)
print(cvtree_derived3)

#Seed 4
set.seed(4)
index <- sample(1:nrow(df_clean), 0.8 * nrow(df_clean))
train_cv <- df_clean[index, ]
valid_cv <- df_clean[-index, ]

tree_cv <- rpart(wl_home ~ fg_pct_home + ast_home + fg3_pct_home + 
                   dreb_away + shoot_diff + team_avg_pts_home,
                 data = train_cv,
                 method = "class")

pred_cv_tree <- predict(tree_cv, valid_cv, type = "class")
cvtree_derived4 <- mean(pred_cv_tree == valid_cv$wl_home)
print(cvtree_derived4)

#####Task 3 Conclusions:
#RMSE without derived attributes ranged from 8.90 to 9.08
#RMSE with derived attributes ranged from 8.67 to 8.82, it had an improvement of about 0.23 points in RMSE
#Accuracy without derived attributes ranged from 0.698 to 0.715
#Accuracy with derived attributes ranged from 0.791 to 0.795 so it had an improvement of about 8-9%
#Overall, both models improved with derived attributes
#The row based attribute of shooting difference was probably more effective as shooting differential is directly tied to scoring and winning
#team_avg_pts_home was an aggregated attribute and added more historical context per team
#To determine statistical significance cross validation was done with 4 different random seeds
#If the improvement were due to random variation it would not hold consistently
#The improvement held across all 4 seeds for both models which is strong evidence
#the derived attributes are genuinely useful and not just a lucky split


