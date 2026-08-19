library(tidyverse)
library(scales)
library(cluster)

set.seed(123)

# Load cleaned data
match <- read.csv("C:/Users/Christian/Desktop/match_clean.csv")
team <- read.csv("C:/Users/Christian/Desktop/team_attr_clean.csv")

# Match each team to its league using both home and away team IDs
team_leagues <- bind_rows(
  match %>% select(league_id, team_api_id = home_team_api_id),
  match %>% select(league_id, team_api_id = away_team_api_id)
) %>%
  distinct(team_api_id, league_id)

team_data <- team %>%
  left_join(team_leagues, by = "team_api_id")

# Average the tactical ratings for each league
league_style <- team_data %>%
  group_by(league_id) %>%
  summarise(
    build_up_speed = mean(buildUpPlaySpeed, na.rm = TRUE),
    build_up_passing = mean(buildUpPlayPassing, na.rm = TRUE),
    chance_passing = mean(chanceCreationPassing, na.rm = TRUE),
    chance_crossing = mean(chanceCreationCrossing, na.rm = TRUE),
    chance_shooting = mean(chanceCreationShooting, na.rm = TRUE),
    pressure = mean(defencePressure, na.rm = TRUE),
    aggression = mean(defenceAggression, na.rm = TRUE),
    width = mean(defenceTeamWidth, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  filter(!is.na(league_id)) %>%
  na.omit()

# Scale the tactical variables before clustering
style_scaled <- league_style %>%
  select(-league_id) %>%
  scale()

# Run k-means clustering
clusters <- kmeans(style_scaled, centers = 4, nstart = 25)

league_style$tactical_cluster <- factor(clusters$cluster)

# Add shorter league labels for the graphs
league_names <- data.frame(
  league_id = c(1, 1729, 4769, 7809, 10257, 13274, 15722, 17642, 19694, 21518, 24558),
  league_name = c("BEL", "ENG", "FRA", "GER", "ITA", "NED", "POL", "POR", "SCO", "ESP", "SUI")
)

league_style <- league_style %>%
  left_join(league_names, by = "league_id")

# Rename clusters after looking at their average tactical profiles
league_style$tactical_cluster <- recode(
  league_style$tactical_cluster,
  "1" = "High Intensity",
  "2" = "Possession",
  "3" = "Balanced",
  "4" = "Defensive"
)

league_style$tactical_cluster <- factor(league_style$tactical_cluster)

# PCA plot: shows which leagues are tactically similar
pca <- prcomp(style_scaled)
pca_var <- summary(pca)$importance[2, 1:2]

pca_data <- as.data.frame(pca$x[, 1:2]) %>%
  mutate(
    tactical_cluster = league_style$tactical_cluster,
    league_name = league_style$league_name
  )

ggplot(pca_data, aes(PC1, PC2, color = tactical_cluster, label = league_name)) +
  geom_point(size = 4, alpha = 0.9) +
  geom_text(vjust = -0.8, size = 3) +
  theme_minimal() +
  labs(
    title = "PCA Projection of League Tactical Identities",
    subtitle = "Leagues closer together have more similar tactical profiles",
    x = paste0("Tactical Dimension 1 (", round(pca_var[1] * 100, 1), "% variance)"),
    y = paste0("Tactical Dimension 2 (", round(pca_var[2] * 100, 1), "% variance)"),
    color = "Tactical Cluster"
  )

# Compare the average ratings inside each cluster
cluster_profile <- league_style %>%
  group_by(tactical_cluster) %>%
  summarise(
    across(
      c(build_up_speed, build_up_passing, chance_passing, chance_crossing,
        chance_shooting, pressure, aggression, width),
      mean,
      na.rm = TRUE
    ),
    .groups = "drop"
  )

cluster_profile_long <- cluster_profile %>%
  pivot_longer(
    cols = -tactical_cluster,
    names_to = "tactical_attribute",
    values_to = "average_rating"
  )

ggplot(cluster_profile_long, aes(tactical_attribute, average_rating, fill = tactical_cluster)) +
  geom_col(position = "dodge") +
  coord_flip() +
  theme_minimal() +
  labs(
    title = "Tactical Characteristics by League Cluster",
    subtitle = "Shows what separates each tactical cluster",
    x = "Tactical Attribute",
    y = "Average Rating",
    fill = "Tactical Cluster"
  )

# Heatmap: compares every league across the tactical attributes
heatmap_data <- league_style %>%
  select(
    league_name,
    tactical_cluster,
    build_up_speed,
    build_up_passing,
    chance_passing,
    chance_crossing,
    chance_shooting,
    pressure,
    aggression,
    width
  ) %>%
  pivot_longer(
    cols = -c(league_name, tactical_cluster),
    names_to = "tactical_attribute",
    values_to = "average_rating"
  )

ggplot(heatmap_data, aes(tactical_attribute, league_name, fill = average_rating)) +
  geom_tile() +
  coord_flip() +
  theme_minimal() +
  labs(
    title = "League Tactical DNA Heatmap",
    subtitle = "Compares tactical fingerprints across European leagues",
    x = "Tactical Attribute",
    y = "League",
    fill = "Average Rating"
  )

# Quick tables for pres
league_style %>%
  select(league_name, tactical_cluster)

cluster_profile