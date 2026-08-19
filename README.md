# European Soccer Analytics

An R-based data analytics project exploring tactical patterns, league identities, and performance trends across European professional soccer.

The project uses data from **25,000+ European soccer matches** and applies data cleaning, statistical analysis, clustering, decision trees, regression, and visualization techniques to investigate patterns across teams and leagues.

## Project Overview

European soccer leagues are often associated with different styles of play. This project explores whether those differences can be identified through data.

Using R, the project analyzes match, team, player, and tactical attribute data to identify patterns and compare tactical characteristics across European leagues.

The analysis includes data preparation, clustering, dimensionality reduction, predictive modeling, and visualization.

## Technologies & Methods

- R
- RStudio
- Data Cleaning & Transformation
- Exploratory Data Analysis
- Statistical Modeling
- Clustering
- Principal Component Analysis (PCA)
- Decision Trees
- Quadratic Regression
- Data Visualization

## Analysis Workflow

### 1. Data Cleaning

The original soccer data was processed and cleaned using R before analysis.

The cleaning workflow prepares data covering:

- Countries and leagues
- Matches
- Players and player attributes
- Teams and team attributes

The resulting cleaned datasets are stored in the `data/` directory.

### 2. Clustering & Tactical Analysis

Clustering techniques were used to identify similarities between tactical profiles and group leagues based on shared characteristics.

The analysis considers tactical attributes such as:

- Defensive pressure
- Defensive aggression
- Defensive width
- Build-up speed
- Build-up passing
- Chance creation passing
- Chance creation crossing
- Chance creation shooting

### 3. Principal Component Analysis

Principal Component Analysis (PCA) was used to reduce multiple tactical variables into a smaller number of dimensions, making it easier to visualize similarities and differences between league tactical identities.

![PCA Projection of League Tactical Identities](visuals/pca.png)

The PCA projection provides a visual representation of how European leagues group together based on tactical similarity.

### 4. Tactical DNA Heatmap

A heatmap was created to compare tactical characteristics across leagues.

![League Tactical DNA Heatmap](visuals/heatmap.png)

The visualization makes it possible to compare tactical fingerprints across leagues and identify areas where playing styles differ or overlap.

### 5. Decision Tree Analysis

Decision-tree modeling was used as an additional method for examining relationships within the soccer data and identifying variables useful for separating observations into meaningful groups.

### 6. Regression Analysis

Quadratic regression was also used to investigate nonlinear relationships between variables and soccer performance.

## Repository Structure

```text
european-soccer-analytics/
│
├── README.md
│
├── R/
│   ├── data-cleaning.R
│   ├── clustering.R
│   ├── decision-tree.R
│   └── quadratic-regression.R
│
├── data/
│   ├── Country.csv
│   ├── League.csv
│   ├── Match.csv.xlsx
│   ├── Player.csv
│   ├── Player_Attributes.csv
│   ├── sqlite_sequence.csv
│   ├── Team.csv
│   └── Team_Attributes.csv
│
├── visuals/
│   ├── pca.png
│   └── heatmap.png
│
└── report/
    └── final-report.docx
```

## Key Takeaways

This project demonstrates an end-to-end analytics workflow using R, including:

- Cleaning and preparing real-world datasets
- Working with large relational sports datasets
- Performing exploratory and statistical analysis
- Applying clustering techniques
- Using PCA for dimensionality reduction
- Building decision-tree and regression models
- Creating interpretable data visualizations
- Communicating analytical findings through a research report

## Data

The repository contains the cleaned datasets used by the R analysis.

The data covers European soccer leagues, matches, teams, players, and associated attributes used throughout the project.

## Research Report

The complete research report is available in:

`report/final-report.docx`

It provides additional discussion of the project's methodology, analysis, results, and conclusions.

## Project Context

This project was completed as an academic group research project focused on applying data analytics and statistical methods to European professional soccer data.
