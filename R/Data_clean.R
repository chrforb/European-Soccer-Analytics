# ==========================================
# DATA LOADING & SYSTEMATIC CLEANING
# ==========================================

# Set the working directory (The "Speed Dial" for your files)
setwd("C:/Users/pc/Documents/IUI/I421/eruo_soccer-main")

# 1. Load the datasets directly by filename
match_data <- read.csv("Match.csv", stringsAsFactors = FALSE)
player_attributes <- read.csv("Player_Attributes.csv", stringsAsFactors = FALSE)
team_attributes <- read.csv("Team_Attributes.csv", stringsAsFactors = FALSE)
player_data <- read.csv("Player.csv", stringsAsFactors = FALSE)

# ------------------------------------------
# Cleaning the Match Table
# ------------------------------------------
# Find lineup columns and specific XML-corrupted fields
lineup_cols <- grep("home_player|away_player", names(match_data), value = TRUE)
forbidden_cols <- c("goal", "shoton", "shotoff", "foulcommit", "card", "cross", "corner", "possession")

# Keep only the columns that are NOT in the forbidden/lineup lists
cols_to_keep <- setdiff(names(match_data), c(lineup_cols, forbidden_cols))
match_clean <- match_data[, cols_to_keep]

# Filter for matches that have Bet365 home win odds available
match_clean <- match_clean[!is.na(match_clean$B365H), ]

# ------------------------------------------
# Cleaning Player Attributes
# ------------------------------------------
# Apply Mean Substitution to numeric columns
num_cols_p <- sapply(player_attributes, is.numeric)
player_attributes[num_cols_p] <- lapply(player_attributes[num_cols_p], function(x) {
  x[is.na(x)] <- mean(x, na.rm = TRUE)
  return(x)
})

# Remove 'muddy' work rate values (keeping only high, medium, low)
valid_rates <- c("high", "medium", "low")
player_attr_clean <- player_attributes[player_attributes$attacking_work_rate %in% valid_rates & 
                                         player_attributes$defensive_work_rate %in% valid_rates, ]

# ------------------------------------------
# Metric Standardization (Lbs to Kg)
# ------------------------------------------
player_clean <- player_data
player_clean$weight <- player_clean$weight * 0.453592

# ------------------------------------------
# Handling Team Attributes
# ------------------------------------------
# Remove columns with excessive missing data
team_attr_clean <- team_attributes[, names(team_attributes) != "buildUpPlayDribbling"]

# Identify tactical columns (excluding dates, IDs, and class labels)
attr_cols <- setdiff(names(team_attr_clean), c("date", "id", "team_fifa_api_id", "team_api_id"))
attr_cols <- attr_cols[!grepl("Class$", attr_cols)]

# Force numeric conversion (replaces merge conflict text with NAs)
team_attr_clean$team_api_id <- as.numeric(team_attr_clean$team_api_id)
for(col in attr_cols) {
  team_attr_clean[[col]] <- as.numeric(team_attr_clean[[col]])
}

# Keep only the rows that successfully converted to numbers
team_attr_clean <- team_attr_clean[complete.cases(team_attr_clean), ]