rm(list = ls())

library(tidyverse)   
library(dplyr)
library(stringr)    
library(forcats)

# -----------------------------
# Reading in and viewing the data
# -----------------------------
nfl <- read.csv("Final Proj/play_by_play_2024.csv", stringsAsFactors = TRUE)
nfl_test <- nfl

# -----------------------------
# Data cleaning
# -----------------------------

# variable list
vars <- c(
  "season_type", "week",
  "yardline_100",
  "quarter_seconds_remaining", "half_seconds_remaining", "game_seconds_remaining", "game_half",
  "qtr", "down", "goal_to_go",
  "ydstogo", "ydsnet",
  "yards_gained", "shotgun", "no_huddle", "qb_dropback", "qb_scramble",
  "pass_length", "pass_location", "air_yards", "yards_after_catch",
  "run_location", "run_gap",
  "posteam_score", "score_differential",
  "series_result",
  "play_type",
  "fixed_drive_result"
)

# subset to runs/passes + select variables

nfl <- nfl %>%
  filter(play_type %in% c("run", "pass")) %>%
  select(all_of(vars))

# -----------------------------
# Cleaning X variables: missing pass info on run plays
# -----------------------------
nfl$pass_length <- ifelse(nfl$pass_length == "", "No Pass", as.character(nfl$pass_length))
nfl$pass_location <- ifelse(nfl$pass_location == "", "No Pass", as.character(nfl$pass_location))
nfl$air_yards <- ifelse(is.na(nfl$air_yards), 0, nfl$air_yards)
nfl$yards_after_catch <- ifelse(is.na(nfl$yards_after_catch), 0, nfl$yards_after_catch)

# -----------------------------
# Cleaning X variables: missing run info on pass plays
# -----------------------------
nfl$run_location <- ifelse(nfl$run_location == "", "No Run", as.character(nfl$run_location))
nfl$run_gap <- ifelse(nfl$run_gap == "", "No Run", as.character(nfl$run_gap))

# -----------------------------
# Assign character variables to factors
# -----------------------------
nfl$run_location <- as.factor(nfl$run_location)
nfl$run_gap <- as.factor(nfl$run_gap)
nfl$pass_length <- as.factor(nfl$pass_length)
nfl$pass_location <- as.factor(nfl$pass_location)

# -----------------------------
# Remove NA downs (kickoffs, punts, etc.)
# -----------------------------
nfl <- nfl[!is.na(nfl$down), ]

# -----------------------------
# Creating the Y variable: play success
# -----------------------------
nfl$playsuccess <- as.factor(ifelse(nfl$yards_gained >= 5, "Success", "Fail"))

# remove yards_gained to avoid leakage
nfl <- nfl[, !(names(nfl) == "yards_gained")]

#Saving Cleaned Data in an rds file to get into my files with other analysis
saveRDS(nfl, file = "Final Proj/nfl_clean.rds")
