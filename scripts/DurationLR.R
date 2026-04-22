setwd("~/Documents/Analysis/Duration_Analysis")

library(dplyr)
library(ggplot2)
library(stringr)
library(readxl)
library(glmnet)
library(rpart)
library(rpart.plot)

data <-read_excel('../AllReactors/cleandata01-15.xls')

data <- data %>%
  mutate(across(c(ConstYr, GridYr, CommYr, GridDur, CommDur, 
                  N_GridDur, N_CommDur, OCC_2020, Age2025, 
                  ShutYr, AgeShut), as.numeric))

data <- data %>%
  mutate(across(c(MWth, MWgross, MWnet,cumMWcountry, 
                  cumNumcountry, TMI, Chor, Fuku, Import, unitN), as.integer))

#Filter out reactors that are under construction
OR <- data %>% 
  filter(Status2025 != "UndConst")

OR <- OR %>%
  mutate(Type = if_else(Type %in% c("PWR", "BWR", "GCR", "LWGR","PHWR","FBR"),
                       Type,
                       "Other"))
OR <- OR %>%
  mutate(Type = ifelse(Type == "LWGR","BWR",Type))

OR$N_GridDur[OR$N_GridDur > 50.] <- NA




#Make a dataset for the regressions
data <-read_excel('RegressData5.xls')

data <- data %>%
  mutate(across(c(TPES1yrCAGR,TPES5yrCAGR), as.numeric))

data <- data %>%
  mutate(Type = if_else(Type %in% c("PWR", "BWR", "GCR", "LWGR","PHWR","FBR"),
                        Type,
                        "Other"))
data <- data %>%
  mutate(Type = ifelse(Type == "LWGR","BWR",Type))

data86 <- data %>% 
  filter(year_int > 1985)

#Run a Lasso regression
#LASSO requires y and X to have same number of rows, 
# but model.matrix drops NAs, so need to filter data to complete cases
df_complete <- data %>%
  filter(complete.cases(.))

# --- Prepare data ---
y <- df_complete[[2]]                    # dependent variable, can be col 2 or 3
X <- df_complete[, 5:ncol(data)]           # predictors (columns 5+)

# glmnet needs a matrix for X, standard LASSO
#Option 1
X_mat <- model.matrix(~ ., X)[, -1]   # remove intercept from the matrix

#Option 2. Or this one creates all 2-way interactions
# form <- as.formula("~ .^2")
# X_mat <- model.matrix(form, data = X)[, -1]

#Option 3. Or this one squares all numeric variables
# numeric predictors only
#num_vars <- names(df_complete)[sapply(df_complete, is.numeric)]
#num_vars <- setdiff(num_vars, "y")

#for (v in num_vars) {
#  df[[paste0(v, "_sq")]] <- df_complete[[v]]^2
#}

# create model matrix
#X_mat <- model.matrix(y ~ . -1, data = df_complete)

# --- Fit LASSO with cross-validation ---
lasso_fit <- cv.glmnet(
  X_mat, y,
  alpha = 1,         # LASSO penalty
  nfolds = 10        # default CV folds
)

# View the lambda that minimizes prediction error
lasso_fit$lambda.min

# --- Extract coefficients at the best lambda ---
coef(lasso_fit, s = "lambda.min")


#-------------Run a decision tree--------------
y_col <- names(data)[2]

formula_tree <- as.formula(
  paste(y_col, "~", paste(names(data)[5:(ncol(data)-2)], collapse = " + "))
)

# Fit the tree
tree_model <- rpart(
  formula_tree,
  data = data,
  method = "anova"        
)

rpart.plot(tree_model, type = 2, extra = 1, fallen.leaves = TRUE)
