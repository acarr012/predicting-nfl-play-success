rm(list = ls())

#importing my libraries
library(tidyverse) 
library(reshape2)
library(scales)

#Reading in Data from my RDS file
nfl <- readRDS("Final Proj/nfl_clean.rds")

# trying to cluster
cluster_vars <- c(
  "down",
  "ydstogo",
  "yardline_100",
  "score_differential",
  "game_seconds_remaining",
  "half_seconds_remaining"
)

#subseting our data
nfl_x <- nfl %>% select(cluster_vars)

# standardizing our data
nfl_stand <- apply(nfl_x, 2, function(x)(x - mean(x))/sd(x))

# creating an elbow plot with our standardized data
wss <- (nrow(nfl_stand) - 1)*sum(apply(nfl_stand,2,var))
for (i in 2:15){
  wss[i] <- sum(kmeans(nfl_stand, centers = i)$withinss)
} 
ggplot() +
  geom_point(aes(x = 1:15, y = wss)) +
  geom_line(aes(x = 1:15, y = wss))

#set seed and make a kmeans clusters
set.seed(239479)
nfl_kmeans <- kmeans(nfl_stand, centers = 4)

nfl_x_clustered <- nfl_x
nfl_x_clustered$km_cluster <- as.factor(nfl_kmeans$cluster)

nfl_long <-melt(nfl_x_clustered, id.vars = "km_cluster")


ggplot(data = nfl_long) + 
  geom_boxplot(aes(x = km_cluster, y = value, fill = km_cluster)) +
  facet_wrap(~variable, scales = "free") +
  scale_fill_brewer("Grouping", palette = "Dark2") +
  labs(title = "K-means Clusters of NFL Plays",
       x = "Cluster", y = "Value")

# Cluster 1: Early-Game, Neutral Situation Plays
# Cluster 2: Short-Yardage, Mid-Game Plays
# Cluster 3: Late-Game, Trailing / Desperate Situations
# Cluster 4: Mid-to-Late Game, Playing With a Lead

nfl$km_cluster <- as.factor(nfl_kmeans$cluster)

# how prevalent are these clusters
nfl %>%
  group_by(km_cluster, playsuccess) %>%
  count()


nfl2 <- nfl
# Color-blind-safe success/fail colors
success_palette <- c(
  "Success" = "#009E73",  # green
  "Fail"    = "#D55E00"   # red
)

# Calculate percent by cluster and play_success within each play_type
play_tendencies <- nfl2 %>%
  group_by(km_cluster, play_type, playsuccess) %>%
  summarise(n = n(), .groups = "drop") %>%
  group_by(km_cluster, play_type) %>%
  mutate(percent = n / sum(n))

# Plot: Success/Fail at the base, facets for Run/Pass
ggplot(play_tendencies, 
       aes(x = factor(km_cluster), y = percent, fill = playsuccess)) +
  geom_col(position = "fill") +
  scale_y_continuous(labels = scales::percent_format()) +
  scale_fill_manual(values = success_palette) +
  labs(
    title = "Play Success Rates by Cluster",
    x = "Cluster",
    y = "Percent of Plays",
    fill = "Play Success"
  ) +
  theme_minimal(base_size = 14)