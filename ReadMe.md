# Predicting NFL Play Success

**Authors:** Spencer French, Bryce Hammar, and Alex Carr

---

## Project Overview

The goal of this project is to predict and analyze the probability that an NFL play will be “successful.” In our analysis, a **successful** play is defined as any play that gains **five or more yards**.

We chose to use a GLM utilizing Ridge and Lasso penalized regression and a Random Forest model. This combination allowed us to balance predictive performance with interpretability and better understand interactions in the data. For the K-Means Clustering we did, we used an elbow plot to determine that 4 clusters were the optimal number of clusters.

Because our model had relatively few predictor variables, the base MLE model performed nearly identically to the Ridge and Lasso models. Therefore, we used MLE as our final GLM:

- Lasso AUC = 0.856
- MLE AUC = 0.856
- Ridge AUC = 0.847

The play-by-play data we used comes from a GitHub repository and is available here:  
https://github.com/nflverse/nflverse-data/releases/tag/pbp

The use case for our models and analysis is to give coaches recommendations on how to generate more **successful** NFL plays and, ultimately, win more football games.

---

## Data Sources and Preparation

After downloading the data from:  
https://github.com/nflverse/nflverse-data/releases/tag/pbp

we examined the full dataset and selected fields we thought would be useful for modeling. In total, we chose approximately **27 variables** to include.

Next, we:

1. **Subset the data** to only include **run** and **pass** plays, since those are the only play types we wanted to study.
2. **Handled missing values**:
   - On pass plays, the run-related fields were `NA`.
   - On run plays, the pass-related fields were `NA`.
   - We replaced these missing values with `"No Run"` or `"No Pass"` depending on the situation.
3. **Converted** relevant character variables to factors.

After this process, we had a cleaned dataset ready for clustering, GLM modeling, and random forest modeling.

---

## Code Execution

To execute the code, you must work within an **R Project**.

1. Open the R Project.
2. Run the **'DataCleaning.R'** first.
   - This script saves a cleaned `.rds` file (e.g., `nfl_clean.rds`) to your device.
3. After that, you can run:
   - the **'Kmeans_Clustering.R'** script,
   - the **'Random_Forest_nfl.R'** script, and
   - the **'LassoRidgeRegression.R'** script.

Before running any of these scripts, make sure you have installed all required packages listed below.

The file **`PRESENTATION Stat 172 Final.Rmd`** is the R Markdown file we use to knit to a PowerPoint. This allows us to update our code and simply re-knit the presentation instead of manually re-uploading updated visuals.

---

## Required Packages

To properly run the code, install the following packages:
install.packages(c(
"tidyverse",
"reshape2",
"scales",
"pROC",
"glmnet",
"forcats",
"lubridate",
"randomForest",
"ggplot2",
"RColorBrewer",
"tidymodels",
"rpart",
"rpart.plot",
"viridis",
"sp"
))

## Required Packages

We used ChatGPT as a tool during this project. Below are links to the relevant conversations:

- https://chatgpt.com/share/69377378-0080-800a-8b8a-3d4d52c7f530
- https://chatgpt.com/share/69377378-0080-800a-8b8a-3d4d52c7f530
- https://chatgpt.com/share/69377a76-9cf0-800a-9234-2dc1c7707f6e
