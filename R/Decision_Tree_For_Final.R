

#install.packages("party")       
#install.packages("rpart")       
#install.packages("rpart.plot")  
#install.packages("readxl")      

library(party)
library(rpart)
library(rpart.plot)
library(readxl)




setwd("C:/Users/mcmai/Desktop/excels")


match = read_xlsx("Match.csv.xlsx")         
team = read.csv("Team.csv")                
team_at = read.csv("Team_Attributes.csv")     
player = read.csv("Player.csv")              
player_at = read.csv("Player_Attributes.csv") 

#Included this to make sure it loaded correctly
str(match)
dim(match)



#Here we are creating an outcome column, which look at the goals scored and label each match with the result
# home scored more = HomeWin
# away scored more = AwayWin
# same score = Draw

match$outcome = ifelse(match$home_team_goal > match$away_team_goal, "HomeWin",
                 ifelse(match$home_team_goal < match$away_team_goal, "AwayWin",
                        "Draw"))

# Tells R this is a category not a number
# Otherwise it might treat it like a math problem
match$outcome = as.factor(match$outcome)

# lets see how many matches ended in each result
table(match$outcome)



#For this section I'm creating features, which will be used for predictions.
# basically I'm just give the model as much useful info as possible and it figures out the patterns


match$goal_diff = match$home_team_goal - match$away_team_goal

# I'm average the odds from 6 different bookmakers
# lower odds = more likely to happen 
match$avg_home_odds = rowMeans(match[, c("Bet365 home win odds", "Bet&Win home win odds", "Interwetten home win odds", "Ladbrokes home win odds", "William Hill home win odds", "VC Bet home win odds")], na.rm = TRUE)

match$avg_draw_odds = rowMeans(match[, c("Bet365 draw odds", "Bet&Win draw odds", "Interwetten draw odds", "Ladbrokes draw odds", "William Hill draw odds", "VC Bet draw odds")], na.rm = TRUE)

match$avg_away_odds = rowMeans(match[, c("Bet365 away win odds", "Bet&Win away win odds", "Interwetten away win odds","Ladbrokes away win odds","William Hill away win odds", "VC Bet away win odds")], na.rm = TRUE)

# convert odds into a probability by doing 1 divided by the odds
match$implied_home = 1 / match$avg_home_odds
match$implied_draw = 1 / match$avg_draw_odds
match$implied_away = 1 / match$avg_away_odds

# home edge = how much more likely home win is compared to away win
# If the number is positive, that means bookmakers think home team is more likely to win
match$home_edge = match$implied_home - match$implied_away


# For this section im using the player attribute table and adding team playing style stats to each match

# tell R the date column is actually a date, not just text
team_at$date = as.Date(team_at$date, format = "%m/%d/%Y")

# This is finding the most recent date recorded for each team
team_latest = aggregate(date ~ team_api_id, data = team_at, FUN = max)

# While this is keep only those rows that match the most recent date
team_at_latest = merge(team_latest, team_at, by = c("team_api_id", "date"))

# Here im pick the columns I want to use as features
home_attrs = team_at_latest[, c("team_api_id", "buildUpPlaySpeed", "buildUpPlayPassing", "chanceCreationPassing", "chanceCreationShooting", "defencePressure", "defenceAggression", "defenceTeamWidth")]

# stick "home_" at the start of each column name so we know its the home teams stats
colnames(home_attrs)[-1] = paste0("home_", colnames(home_attrs)[-1])

# same thing for away
away_attrs = home_attrs
colnames(away_attrs) = gsub("^home_", "away_", colnames(away_attrs))
colnames(away_attrs)[1] = "team_api_id"


match = merge(match, home_attrs, by.x = "home_team_api_id", by.y = "team_api_id", all.x = TRUE)
match = merge(match, away_attrs, by.x = "away_team_api_id", by.y = "team_api_id", all.x = TRUE)

features = c("avg_home_odds", "avg_draw_odds", "avg_away_odds", "implied_home", "implied_draw", "implied_away", "home_edge", "home_buildUpPlaySpeed", "away_buildUpPlaySpeed", "home_buildUpPlayPassing",  "away_buildUpPlayPassing", "home_chanceCreationPassing",  "away_chanceCreationPassing", "home_chanceCreationShooting", "away_chanceCreationShooting", "home_defencePressure","away_defencePressure","home_defenceAggression",  "away_defenceAggression", "home_defenceTeamWidth", "away_defenceTeamWidth")


model_data = match[, c(features, "outcome")]

# remove any rows with missing values
model_data = na.omit(model_data)




# Here im splitting the data into training and test sets
# training data = 70%
# test data = 30%
# I also included a set.seed(), because without this we'd get a slightly different split each run which makes it hard to compare results

set.seed(1234)
ind = sample(2, nrow(model_data), replace = TRUE, prob = c(0.7, 0.3))
trainData = model_data[ind == 1, ]   
testData = model_data[ind == 2, ]   

cat("Training rows:", nrow(trainData), " | Test rows:", nrow(testData), "\n")


# ctree
# the formula just tells R what to predict and what info to use
# outcome, feature1 + feature2 basically means "predict outcome using these columns"
myFormula_ctree = outcome ~ avg_home_odds + avg_draw_odds + avg_away_odds +
                             implied_home + implied_draw + implied_away + home_edge +
                             home_buildUpPlaySpeed + away_buildUpPlaySpeed +
                             home_buildUpPlayPassing + away_buildUpPlayPassing +
                             home_chanceCreationPassing + away_chanceCreationPassing +
                             home_chanceCreationShooting + away_chanceCreationShooting +
                             home_defencePressure + away_defencePressure +
                             home_defenceAggression + away_defenceAggression +
                             home_defenceTeamWidth + away_defenceTeamWidth

# train the model on our training data
match_ctree = ctree(myFormula_ctree, data = trainData)

# print the decision rules as text then draw the tree as a diagram
print(match_ctree)
plot(match_ctree, main = "ctree - Match Outcome")
plot(match_ctree, type = "simple", main = "ctree - Match Outcome (simple)")

# confusion matrix on the training data
# its basically a table showing what the model predicted vs what actually happened
# the numbers going diagonally top-left to bottom-right are the correct predictions
cat("\n-- ctree: Training Confusion Matrix --\n")
print(table(Predicted = predict(match_ctree), Actual = trainData$outcome))

# now test it on data the model hasn't seen before (the 30% we held back)
ctree_pred = predict(match_ctree, newdata = testData)

cat("\n-- ctree: Test Confusion Matrix --\n")
cm_ctree = table(Predicted = ctree_pred, Actual = testData$outcome)
print(cm_ctree)

# accuracy = how many did we get right out of the total
ctree_acc = sum(diag(cm_ctree)) / sum(cm_ctree)
cat("ctree Test Accuracy:", round(ctree_acc * 100, 2), "%\n") # I run this again later, because honestly got to lazy to look for it as the code got larger


# rpart using gini split
# same formula as before
myFormula_rpart = outcome ~ avg_home_odds + avg_draw_odds + avg_away_odds +
                              implied_home + implied_draw + implied_away + home_edge +
                              home_buildUpPlaySpeed + away_buildUpPlaySpeed +
                              home_buildUpPlayPassing + away_buildUpPlayPassing +
                              home_chanceCreationPassing + away_chanceCreationPassing +
                              home_chanceCreationShooting + away_chanceCreationShooting +
                              home_defencePressure + away_defencePressure +
                              home_defenceAggression + away_defenceAggression +
                              home_defenceTeamWidth + away_defenceTeamWidth

# build the tree
# method = "class" tells it we want categories not numbers
# minsplit = 20 means a group needs at least 20 rows before it tries to split again
match_rpart = rpart(myFormula_rpart,
                     data = trainData,
                     method = "class",
                     control = rpart.control(minsplit = 20))


attributes(match_rpart)
summary(match_rpart)
print(match_rpart)


# draw the tree before we prune it
plot(match_rpart, main = "rpart - Before Pruning")
text(match_rpart, use.n = TRUE, all = TRUE, cex = 0.7)
rpart.plot::rpart.plot(match_rpart,
                       main  = "rpart - Match Outcome (Before Pruning)",
                       extra = 104) 

# find the CP value where the error is lowest
opt= which.min(match_rpart$cptable[, "xerror"])
cp_opt = match_rpart$cptable[opt, "CP"]
cat("Optimal CP:", cp_opt, "\n")

# prune the tree
match_pruned = prune(match_rpart, cp = cp_opt)
print(match_pruned)

# draw the tree after pruning
plot(match_pruned, main = "rpart - After Pruning")
text(match_pruned, use.n = TRUE, all = TRUE, cex = 0.8)
rpart.plot::rpart.plot(match_pruned,
                       main  = "rpart - Match Outcome (Pruned)",
                       extra = 104)

# test it on the data it hasnt seen
rpart_pred = predict(match_pruned, newdata = testData, type = "class")

cat("\n-- rpart: Test Confusion Matrix --\n")
cm_rpart = table(Predicted = rpart_pred, Actual = testData$outcome)
print(cm_rpart)

rpart_acc = sum(diag(cm_rpart)) / sum(cm_rpart)
cat("rpart (pruned) Test Accuracy:", round(rpart_acc * 100, 2), "%\n")





# variable importance shows which features the model found most useful
# higher score = that feature was more helpful for making predictions
cat("\n-- Variable Importance (rpart pruned) --\n")
vi = match_pruned$variable.importance
vi_sorted = sort(vi, decreasing = TRUE)
print(round(vi_sorted, 2))

# bar chart so we can see it visually
barplot(vi_sorted,
        las = 2,          
        cex.names = 0.7,      
        main = "Variable Importance - Match Outcome (rpart)",
        col = "steelblue",
        ylab = "Importance")


# rpart using information gain instead of gini
# its worth trying both to see which one works better on our data

# parms = list(split = "information") is the only difference from the other rpart
match_infogain = rpart(myFormula_rpart,
                        data = trainData,
                        method = "class",
                        parms = list(split = "information"))

#same pruning method for previous part
opt_ig =  which.min(match_infogain$cptable[, "xerror"])
cp_ig = match_infogain$cptable[opt_ig, "CP"]
match_infogain_pruned = prune(match_infogain, cp = cp_ig)

rpart.plot::rpart.plot(match_infogain_pruned,
                       main  = "rpart (Information Gain) - Match Outcome (Pruned)",
                       extra = 104)

# check accuracy on test data
ig_pred = predict(match_infogain_pruned, newdata = testData, type = "class")
cm_ig = table(Predicted = ig_pred, Actual = testData$outcome)
ig_acc = sum(diag(cm_ig)) / sum(cm_ig)
cat("\n-- rpart (Information Gain) Test Accuracy:", round(ig_acc * 100, 2), "%\n")

# put both rpart trees next to each other so I could compare them 
par(mfrow = c(1, 2), xpd = TRUE)
rpart.plot::rpart.plot(match_pruned,main = "Gini Split (Pruned)")
rpart.plot::rpart.plot(match_infogain_pruned, main = "Info Gain Split (Pruned)")
par(mfrow = c(1, 1))  


# final summary
# whichever has the highest accuracy on the test data is our best model
cat("ctree Test Accuracy:", round(ctree_acc * 100, 2), "%\n")
cat("rpart (pruned) Test Accuracy:", round(rpart_acc * 100, 2), "%\n")  #Best performing model by .01%
cat("rpart (Info Gain) Test Accuracy:", round(ig_acc * 100, 2), "%\n")
