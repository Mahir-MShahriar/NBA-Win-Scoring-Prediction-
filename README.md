# NBA Win & Scoring Prediction

Predicting NBA home team scores and win/loss outcomes using linear regression and decision trees, with feature engineering and cross-validation on **60,000+ games**.

## Dataset
[Kaggle - NBA Games Dataset](https://www.kaggle.com/datasets/wyattowalsh/basketball) (`game.csv`)

## Overview
Two prediction tasks on the same dataset, one regression (**how many points will the home team score?**) and one classification (**will the home team win?**). The focus was on picking the right features, engineering new ones, and proving the improvements were real using cross-validation.

## Results
| Model | Metric | Baseline | + Derived Features |
|---|---|---|---|
| Linear Regression | RMSE | ~9.0 pts | **~8.7 pts** |
| Decision Tree | Accuracy | ~70% | **~79%+** |

> Both improvements held across **4 random seeds**, not a lucky split.

## Features
**Base features** (selected by correlation analysis):
- `fg_pct_home` - field goal % (strongest predictor at 0.68 correlation)
- `ast_home` - assists (0.61 correlation)
- `fg3_pct_home` - 3-point %
- `dreb_away` - opponent defensive rebounds

**Engineered features:**
- `shoot_diff` - home FG% minus away FG%
- `team_avg_pts_home` - each team's historical home scoring average

## Methods
- Correlation analysis for feature selection
- 80/20 train/test split
- 4-seed cross-validation
- Linear regression + `rpart` decision tree classifier

## Tech Stack
**Language:** R  
**Libraries:** `rpart`

## Files
- `HW3.R` - full code with comments
