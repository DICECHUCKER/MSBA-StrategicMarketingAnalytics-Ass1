# Load required packages
library(conjoint)
library(dplyr)
library(readxl)
library(tidyr)
library(car) # For checking multicollinearity

# Read the datasets
carprofile <- read_excel("self driving car dataset2.xlsx", sheet = 1)
carsrank <- read_excel("self driving car dataset2.xlsx", sheet = 2, col_names = TRUE)
carslevels <- read_excel("self driving car dataset2.xlsx", sheet = 3)

# Ensure the rank column is numeric
carsrank$rank <- as.numeric(carsrank$rank)

# Create a wide format data frame where each respondent is a row and each profile is a column
preferences_matrix <- carsrank %>%
  dplyr::select(respondent, profile, rank) %>%
  pivot_wider(names_from = profile, values_from = rank)

# Remove the respondent column to create a matrix
preferences_matrix <- as.matrix(preferences_matrix[,-1])

# Convert character vectors to factors in carprofile
carprofiles <- carprofile %>%
  mutate(across(everything(), as.factor))

# Convert factors to numeric levels in carprofile
carprofile_levels <- carprofiles %>%
  mutate(across(everything(), as.integer))

# Display the matrix of levels
carprofile_matrix <- as.matrix(carprofile_levels)

# Convert the carslevels data to factors and rename the column to 'levels'
carslevels <- carslevels %>%
  rename(levels = everything()) %>%
  mutate(levels = factor(levels, levels = unique(levels)))

# Convert carslevels to a matrix
carslevels_matrix <- as.matrix(carslevels)

# Create a dataframe from carprofile_matrix
carprofile_df <- as.data.frame(carprofile_matrix)
colnames(carprofile_df) <- colnames(carprofiles)

# Ensure the dataframe has the correct column names for the caModel function
colnames(carprofile_df) <- c("profile", "SafetyFeatures", "AutonomyLevel", "Connectivity", "EnergyEfficiency", "ComfortandLuxury")

carprofile_df <- carprofile_df[,-1]

# Check for multicollinearity
vif(lm(as.vector(preferences_matrix[1, ]) ~ ., data = carprofile_df))

# Estimate part-worth utilities using caModel
model <- caModel(y = preferences_matrix[1, ], x = carprofile_df)

# Display the summary of the model
summary(model)

# Use caUtilities to calculate utilities
utilities <- caUtilities(y = preferences_matrix[1:3,], x = carprofile_df, z = carslevels)

#Model for all customers
conjoint <- Conjoint(y = preferences_matrix, x = carprofile_df, z = carslevels_matrix)

#Segmentation of customers based on the utilities
caSegmentation(y=preferences_matrix, x=carprofile_df, c=3)

#Getting Plots
segments<-caSegmentation(y=preferences_matrix, x=carprofile_df, c=3)
print(segments$seg)
summary(segments)

require(fpc)
plotcluster(segments$util,segments$sclu)

require(fpc)
require(broom)
require(ggplot2)
dcf<-discrcoord(segments$util,segments$sclu)
assignments<-augment(segments$segm,dcf$proj[,1:2])
ggplot(assignments)+geom_point(aes(x=X1,y=X2,color= .cluster))+labs(color="Cluster Assignment",title="K-Means Clustering Results")


