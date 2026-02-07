################################################################################
################################################################################
################################################################################
######                                                                    ######
######            Analysis of Brexit referendum data                      ######
######                                                                    ######
######  This script contains the commands used in the                     ######
######  analysis of the dataset on the Brexit Referendum that             ######  
######  is considered in                                                  ######        
######                                                                    ######
######  Rosenbaum, M. (2017). Local voting figures shed new light         ######
######  on EU referendum. BBC News. [online] 6 Feb.                       ######
######  Available at: https://www.bbc.co.uk/news/uk-politics-38762034.    ######  
######                                                                    ######      
######                                                                    ######
######  ID          - Ward ID number, from 1 to 1070                      ######
######  AreaType    - Type of administrative area in which the ward       ######
######              is situated.                                          ######
######              This takes one of four values: E06, E07, E08 and E09  ######  
######              representing ‘unitary authorities’, ‘non-metropolitan ######
######              districts’, ‘metropolitan districts’ and ‘London      ######
######              boroughs’ respectively. This is included because E08  ######
######              and E09 indicate a large urban area.                  ######
######  RegionName  - Name of the region within which the ward is         ######
######               situated. The possible values are North East,        ######
######             North West, Yorkshire and The Humber, East Midlands,   ######
######              West Midlands, East of England, London,South East and ######
######            South West.                                             ######
######  NVotes    - Total number of votes (‘Leave’plus ‘Remain’)          ######
######  Leave     - Number of ‘Leave’ votes                               ######
######  Postals   - Indicates whether postal votes                        ######  
######            were mixed in with the data prior to counting.          ######
######            P indicates yes, NP indicates no.                       ######
######  Residents - Number of permanent residents                         ######  
######  Households - Number of households                                 ######  
######  MeanAge   - Mean age of permanent residents                       ######
######  AdultMeanAge - Mean age of adult permanent residents              ######
######  Age_0to4    - % of permanent residents aged 0–4                   ######
######  Age_5to7    - % of permanent residents aged 5-7                   
######  Age_8to9 - % of permanent residents aged 8–9
###### Age_10to14 - % of permanent residents aged 10–14
###### Age_15 - % of permanent residents aged 15
###### Age_16to17 - % of permanent residents aged 16–17
###### Age_18to19 - % of permanent residents aged 18–19
###### Age_20to24 - % of permanent residents aged 20–24
###### Age_25to29 - % of permanent residents aged 25–29
###### Age_30to44 - % of permanent residents aged 30–44
###### Age_45to59 - % of permanent residents aged 45–59
###### Age_60to64 - % of permanent residents aged 60–64
###### Age_65to74 - % of permanent residents aged 65–74
###### Age_75to84 - % of permanent residents aged 75–84
###### Age_85to89 - % of permanent residents aged 85–89
###### Age_90plus - % of permanent residents aged 90 and above
###### White - % of permanent residents identifying as White
###### Black - % of permanent residents identifying as Black
###### Asian - % of permanent residents identifying as Asian
###### Indian - % of permanent residents identifying as Indian
###### Pakistani - % of permanent residents identifying as Pakistani
###### Owned - % of households owning their accommodation
###### OwnedOutright - % of households owning outright (no mortgage)
###### SocialRent - % of households renting from social landlords
###### PrivateRent - % of households renting from private landlords
###### NoQuals - % of permanent residents with no qualifications
###### L1Quals - % of residents with Level 1 qualifications
###### L4Quals_plus - % of residents with degree-level qualifications
###### Students - % of permanent residents who are students
###### Unemp - % of permanent residents who are unemployed
###### UnempRate_EA - % of economically active residents unemployed
###### HigherOccup - % of residents in higher-level occupations
###### RoutineOccupOrLTU - % in routine occupations or long-term
###### unemployed
###### Density - Population density (residents per hectare)
###### Deprived - % of households deprived in at least one
###### of four dimensions
###### MultiDepriv - % deprived in at least two dimensions
###### C1C2DE - % of households in social grades C1, C2, D, E
###### C2DE - % in social grades C2, D, E
###### DE - % in social grades D and E
###### 
################################################################################
################################################################################
################################################################################
###############
# Preprocessing
###############
library(mgcv)
Data <- read.csv("ReferendumResults.csv")

str(Data)
summary(Data)

# Identify missing Leave votes
missing <- which(Data$Leave == -1)
length(missing)

# Check for NAs in other columns
colSums(is.na(Data))

Data$AreaType   <- as.factor(Data$AreaType)
Data$RegionName <- as.factor(Data$RegionName)

# Create dataset for model building
model_data <- Data[Data$Leave >= 0, ]
dim(model_data)

# Create dataset for prediction
pred_data <- Data[Data$Leave == -1, ]
dim(pred_data)

# Calculate the proportion of Leave votes
model_data$PropLeave <- model_data$Leave / model_data$NVotes
summary(model_data$PropLeave)

# Histogram of PropLeave
png("leave_proportion_histogram.png", width=800, height=600, res=120)
hist(model_data$PropLeave, breaks=30, 
     main="Distribution of Leave Vote Proportion",
     xlab="Proportion of Leave Votes", 
     col="skyblue", border="white")
dev.off()

###########################
#Exploratory Data Analysis
###########################

# Create age group
model_data$Age_Young   <- with(model_data, Age_18to19 + Age_20to24 + Age_25to29)
model_data$Age_Working <- with(model_data, Age_30to44 + Age_45to59 + Age_60to64)
model_data$Age_Retired  <- with(model_data, Age_65to74 + Age_75to84 + Age_85to89 + Age_90plus)
pred_data$Age_Young   <- with(pred_data, Age_18to19 + Age_20to24 + Age_25to29)
pred_data$Age_Working <- with(pred_data, Age_30to44 + Age_45to59 + Age_60to64)
pred_data$Age_Retired  <- with(pred_data, Age_65to74 + Age_75to84 + Age_85to89 + Age_90plus)

#Fit models
lm_age_young <- lm(PropLeave ~ Age_Young, data=model_data)
lm_age_working <- lm(PropLeave ~ Age_Working, data=model_data)
lm_age_retired <- lm(PropLeave ~ Age_Retired, data=model_data)


# Extract Stats 
get_stats <- function(model) {
  intercept <- round(coef(model)[1], 3)
  slope <- round(coef(model)[2], 3)
  r2 <- round(summary(model)$r.squared, 3)
  return(paste0("y = ", intercept, " + ", slope, "*x, R² = ", r2))
}


stats_age_young <- get_stats(lm_age_young)
stats__age_working <- get_stats(lm_age_working)
stats_age_retired <- get_stats(lm_age_retired)

# Age vs. PropLeave
png("age_vs_leave.png", width=1000, height=600, res=120)
par(mfrow=c(1,3))

plot(model_data$Age_Young, model_data$PropLeave, 
     main="Young Adults (18-29) vs Leave Vote",
     xlab="% Young Adults", ylab="Proportion Leave", pch=19, col=rgb(0,0,1,0.3))
abline(lm_age_young, col="red", lwd=2)
mtext(stats_age_young, side=3, adj=1, line=0.5, cex=0.8, font=2)


plot(model_data$Age_Working, model_data$PropLeave, 
     main="Working Age (30-64) vs Leave Vote",
     xlab="% Working Age", ylab="Proportion Leave", pch=19, col=rgb(0,0,1,0.3))
abline(lm_age_working, col="red", lwd=2)
mtext(stats__age_working, side=3, adj=1, line=0.5, cex=0.8, font=2)

plot(model_data$Age_Retired, model_data$PropLeave, 
     main="Retirement Age (65+) vs Leave Vote",
     xlab="% Retirement Age", ylab="Proportion Leave", pch=19, col=rgb(0,0,1,0.3))
abline(lm_age_retired, col="red", lwd=2)
mtext(stats_age_retired, side=3, adj=1, line=0.5, cex=0.8, font=2)

dev.off()

# Create education level summary variables
model_data$HighEd <- model_data$L4Quals_plus
model_data$LowEd <- model_data$NoQuals + model_data$L1Quals
pred_data$HighEd <- pred_data$L4Quals_plus
pred_data$LowEd <- pred_data$NoQuals + pred_data$L1Quals

#Fit models
lm_highed <- lm(PropLeave ~ HighEd, data=model_data)
lm_lowed <- lm(PropLeave ~ LowEd, data=model_data)

# Extract Stats 
get_stats <- function(model) {
  intercept <- round(coef(model)[1], 3)
  slope <- round(coef(model)[2], 3)
  r2 <- round(summary(model)$r.squared, 3)
  return(paste0("y = ", intercept, " + ", slope, "*x, R² = ", r2))
}


stats_highed <- get_stats(lm_highed)
stats_lowed <- get_stats(lm_lowed)

# Education vs. PropLeave
png("education_vs_leave.png", width=800, height=400, res=120)
par(mfrow=c(1,2))

plot(model_data$HighEd, model_data$PropLeave, 
     main="Higher Education vs Leave Vote",
     xlab="% With Degree-level Education", ylab="Proportion Leave", 
     pch=19, col=rgb(0,0,1,0.3), cex.main=0.9)
abline(lm_highed, col="red", lwd=2)
mtext(stats_highed, side=3, adj=1, line=0.5, cex=0.8, font=2)

plot(model_data$LowEd, model_data$PropLeave, 
     main="Lower Education vs Leave Vote",
     xlab="% With No or Basic Qualifications", ylab="Proportion Leave", 
     pch=19, col=rgb(0,0,1,0.3), cex.main=0.9)
abline(lm_lowed, col="red", lwd=2)
mtext(stats_lowed, side=3, adj=1, line=0.5, cex=0.8, font=2)
dev.off()

# Socioeconomic factors

# Combine Deprived, MultiDepriv, and C1C2DE using the average.
model_data$Deprivation <- with(model_data, (Deprived + MultiDepriv + C1C2DE) / 3)
pred_data$Deprivation <- with(pred_data, (Deprived + MultiDepriv + C1C2DE) / 3)

# Sum the percentages of households renting from social landlords and private landlords.
model_data$Renting <- with(model_data, SocialRent + PrivateRent)
pred_data$Renting <- with(pred_data, SocialRent + PrivateRent)

#Fit models
lm_renting <- lm(PropLeave ~ Age_Young, data=model_data)
lm_deprivation <- lm(PropLeave ~ Deprivation, data=model_data)
lm_unemp <- lm(PropLeave ~ UnempRate_EA, data=model_data)
lm_white <- lm(PropLeave ~ White, data=model_data)

#Extract Stats
get_stats <- function(model) {
  intercept <- round(coef(model)[1], 3)
  slope <- round(coef(model)[2], 3)
  r2 <- round(summary(model)$r.squared, 3)
  return(paste0("y = ", intercept, " + ", slope, "*x | R² = ", r2))
}

stats_renting <- get_stats(lm_renting)
stats_deprivation <- get_stats(lm_deprivation)
stats_unemp <- get_stats(lm_unemp)
stats_white <- get_stats(lm_white)

# Plot with stats at top-right (outside the plot)
png("socioeconomic_vs_leave.png", width=1000, height=800, res=120)
par(mfrow=c(2,2), mar=c(5,4,5,2))  

plot(model_data$Renting, model_data$PropLeave, 
     main="Home renting vs Leave Vote",
     xlab="% Home renting", ylab="Proportion Leave", 
     pch=19, col=rgb(0,0,1,0.3))
abline(lm_renting, col="red", lwd=2)
mtext(stats_renting, side=3, adj=1, line=0.5, cex=0.8, font=2)

plot(model_data$Deprivation, model_data$PropLeave, 
     main="Deprivation vs Leave Vote",
     xlab="% Deprivation", ylab="Proportion Leave", 
     pch=19, col=rgb(0,0,1,0.3))
abline(lm_deprivation, col="red", lwd=2)
mtext(stats_deprivation, side=3, adj=1, line=0.5, cex=0.8, font=2)

plot(model_data$UnempRate_EA, model_data$PropLeave, 
     main="Unemployment vs Leave Vote",
     xlab="% Unemployment Rate", ylab="Proportion Leave", 
     pch=19, col=rgb(0,0,1,0.3))
abline(lm_unemp, col="red", lwd=2)
mtext(stats_unemp, side=3, adj=1, line=0.5, cex=0.8, font=2)

plot(model_data$White, model_data$PropLeave, 
     main="Ethnicity vs Leave Vote",
     xlab="% White", ylab="Proportion Leave", 
     pch=19, col=rgb(0,0,1,0.3))
abline(lm_white, col="red", lwd=2)
mtext(stats_white, side=3, adj=1, line=0.5, cex=0.8, font=2)
dev.off()

# Correlation analysis of continuous variables
potential_vars <- c("Age_Young",  "Age_Retired", "UnempRate_EA",
                    "HighEd", "White","Renting", "Deprivation")

cor_matrix <- cor(model_data[, potential_vars])
png("correlation_matrix.png", width=1000, height=1000, res=120)
heatmap(cor_matrix, 
        main="Correlation Matrix of Potential Predictors",
        cexRow=0.7, cexCol=0.7)
dev.off()

# Check for high correlations and consider removing some
print("Variables with correlation > 0.9:")
high_cor <- which(abs(cor_matrix) > 0.9 & abs(cor_matrix) < 1, arr.ind = TRUE)
length(high_cor)


# Regional differences
png("regional_differences.png", width=800, height=600, res=120)
boxplot(PropLeave ~ RegionName, data=model_data, 
        main="Leave Vote by UK Region",
        xlab="Region", ylab="Proportion Leave", 
        col=rgb(0,0,1,0.3),
        las=2, cex.axis = 0.8, 
        cex.lab  = 0.9,  
        cex.main = 1.)
dev.off()

# Create the contingency table
contingency_tab <- table(model_data$RegionName, model_data$AreaType)
print(contingency_tab)
chi_test <- chisq.test(contingency_tab)
print(chi_test)

# From the chisquare test, there is strong association between RegionName and 
# AreaType, so we will only include RegionName in model building

###############
# Implement PCA
###############

pca_vars <- potential_vars

# Perform PCA on all selected variables
full_pca <- prcomp(model_data[, pca_vars], scale = TRUE)
summary(full_pca)

# Scree plot to decide how many PCs to keep
png("full_pca_scree.png", width=800, height=600, res=100)
par(mfrow=c(1,2))
# Variance explained by each component
plot(full_pca$sdev^2/sum(full_pca$sdev^2), type="b", 
     xlab="Principal Component", ylab="Proportion of Variance Explained",
     main="Scree Plot")
# Cumulative variance
plot(cumsum(full_pca$sdev^2/sum(full_pca$sdev^2)), type="b",
     xlab="Principal Component", ylab="Cumulative Proportion of Variance",
     main="Cumulative Variance Explained")
dev.off()

# Add principal components to the model data
for(i in 1:3) {
  model_data[[paste0("PC", i)]] <- full_pca$x[, i]
}

# Transform the prediction data using the same PCA
pred_pca <- predict(full_pca, pred_data[, pca_vars])
for(i in 1:3) {
  pred_data[[paste0("PC", i)]] <- pred_pca[, i]
}

################
# Model Building
################

# Model without interactions
# Model 1: Linear model with PCs
model1 <- lm(PropLeave ~ PC1 + PC2 + PC3 + RegionName, 
             data=model_data)
summary(model1)

# Model 2: Linear model with full variables
model2 <- lm(PropLeave ~ Age_Young + Age_Retired 
             + UnempRate_EA + HighEd + White + Renting+ RegionName, 
             data=model_data)
summary(model2)

# Model 3: GLM (binomial) with PCs
model3 <- glm(cbind(Leave, NVotes - Leave) ~ PC1 + PC2 + PC3 + RegionName, 
              family=binomial, data=model_data)
summary(model3)

# Model 4: GLM (binomial) with full variables
model4 <- glm(cbind(Leave, NVotes - Leave) ~ Age_Young + Age_Retired 
              + UnempRate_EA + HighEd + White + Renting+ RegionName, 
              family=binomial, data=model_data)
summary(model4)

# Model 5: GAM with smooth terms for PCs
model5 <- gam(PropLeave ~ s(PC1) + s(PC2) + s(PC3) + RegionName, 
              data=model_data)
summary(model5)

# Model 6: GAM with smooth terms for full variables
model6 <- gam(PropLeave ~ s(Age_Young) + s(Age_Retired) 
              + s(UnempRate_EA) + s(HighEd) + s(White) + s(Renting)+ RegionName, 
              data=model_data)
summary(model6)

# Model 7: GAM with binomial family and PCs
model7 <- gam(cbind(Leave, NVotes - Leave) ~ s(PC1) + s(PC2) + s(PC3) + RegionName, 
              family=binomial, data=model_data)
summary(model7)

# Model 8: GAM with binomial family and full variables
model8 <- gam(cbind(Leave, NVotes - Leave) ~ s(Age_Young) + s(Age_Retired) 
              + s(UnempRate_EA) + s(HighEd) + s(White) + s(Renting)+ RegionName, 
              family=binomial, data=model_data)
summary(model8)

# Model diagnostics
png("linear_model_diagnostics.png", width=800, height=800, res=120)
par(mfrow=c(2,2))
plot(model2)
dev.off()

png("glm_diagnostics.png", width=800, height=800, res=120)
par(mfrow=c(2,2))
plot(model3)
dev.off()

# Compare models using AIC and BIC
models <- list(model1, model2, model3, model4, model5, model6, model7, model8)
model_names <- c("Linear PCA", "Linear Full", "GLM PCA (binomial)", "GLM Full (binomial)",
                 "GAM PCA", "GAM Full", "GAM PCA (binomial)", "GAM Full (binomial)")
AIC_values <- sapply(models, AIC)
BIC_values <- sapply(models, BIC)

comparison <- data.frame(
  Model = model_names,
  AIC = AIC_values,
  BIC = BIC_values
)

# Print model comparison
print(comparison)


# Cross-validation to evaluate model performance
set.seed(123) 
n <- nrow(model_data)
k <- 5  
folds <- sample(1:k, n, replace=TRUE)
cv_errors <- matrix(NA, k, 8, dimnames=list(NULL, model_names))

for(i in 1:k) {
  train <- model_data[folds != i, ]
  valid <- model_data[folds == i, ]
  
  cv_model1 <- lm(PropLeave ~ PC1 + PC2 + PC3  + RegionName, 
                  data=train)
  
  cv_model2 <- lm(PropLeave ~ Age_Young + Age_Retired 
                  + UnempRate_EA + HighEd + White + Renting+ RegionName, 
                  data=train)
  
  cv_model3 <- glm(cbind(Leave, NVotes - Leave) ~ PC1 + PC2 + PC3  + 
                     RegionName, 
                   family=binomial, data=train)
  
  cv_model4 <- glm(cbind(Leave, NVotes - Leave) ~ Age_Young + Age_Retired 
                   + UnempRate_EA + HighEd + White + Renting+ RegionName, 
                   family=binomial, data=train)
  
  cv_model5 <- gam(PropLeave ~ s(PC1) + s(PC2) + s(PC3)  + 
                     RegionName, 
                   data=train)
  
  cv_model6 <- gam(PropLeave ~ s(Age_Young) + s(Age_Retired) 
                   + s(UnempRate_EA) + s(HighEd) + s(White) + s(Renting)+ RegionName, 
                   data=train)
  
  cv_model7 <- gam(cbind(Leave, NVotes - Leave) ~ s(PC1) + s(PC2) + s(PC3) + RegionName, 
                   family=binomial, data=train)
  
  cv_model8 <- gam(cbind(Leave, NVotes - Leave) ~ s(Age_Young) + s(Age_Retired) 
                   + s(UnempRate_EA) + s(HighEd) + s(White) + s(Renting)+ RegionName, 
                   family=binomial, data=train)
  
  pred1 <- predict(cv_model1, newdata=valid)
  pred2 <- predict(cv_model2, newdata=valid)
  pred3 <- predict(cv_model3, newdata=valid, type="response")
  pred4 <- predict(cv_model4, newdata=valid, type="response")
  pred5 <- predict(cv_model5, newdata=valid)
  pred6 <- predict(cv_model6, newdata=valid)
  pred7 <- predict(cv_model7, newdata=valid, type="response")
  pred8 <- predict(cv_model8, newdata=valid, type="response")
  
  cv_errors[i, 1] <- mean((valid$PropLeave - pred1)^2)
  cv_errors[i, 2] <- mean((valid$PropLeave - pred2)^2)
  cv_errors[i, 3] <- mean((valid$PropLeave - pred3)^2)
  cv_errors[i, 4] <- mean((valid$PropLeave - pred4)^2)
  cv_errors[i, 5] <- mean((valid$PropLeave - pred5)^2)
  cv_errors[i, 6] <- mean((valid$PropLeave - pred6)^2)
  cv_errors[i, 7] <- mean((valid$PropLeave - pred7)^2)
  cv_errors[i, 8] <- mean((valid$PropLeave - pred8)^2)
}

cv_results <- colMeans(cv_errors)
cv_comparison <- data.frame(
  Model = model_names,
  CV_MSE = cv_results
)
print(cv_comparison)

#Final model selection

# fModel 1: GLM (binomial) with full variables and interactions
fmodel1 <- glm(cbind(Leave, NVotes - Leave) ~ (Age_Young + Age_Retired 
                                               + UnempRate_EA + HighEd + White + Renting)*RegionName, 
               family=binomial, data=model_data)
summary(fmodel1)

# fModel 2: GAM with binomial family and full variables and interactions
fmodel2 <- gam(cbind(Leave, NVotes - Leave) ~ s(Age_Young, by = RegionName) + s(Age_Retired, by = RegionName) 
               + s(UnempRate_EA, by = RegionName) + s(HighEd, by = RegionName) + s(White, by = RegionName) + s(Renting, by = RegionName)+ RegionName, 
               family=binomial, data=model_data)
summary(fmodel2)

cat("GAM AIC Comparison:\n")
print(AIC(fmodel1, fmodel2))
cat("GAM BIC Comparison:\n")
print(BIC(fmodel1, fmodel2))

# Based on the analysis, choose the fmodel2
final_model <- fmodel2 

# Model diagnostics
png("final_model_diagnostics.png", width=800, height=400, res=120)
par(mfrow=c(1,2))
gam.check(fmodel2)
dev.off()

# Make predictions for the test data
pred <- predict(final_model, newdata=pred_data, type="response", se.fit=TRUE)

pred_prop <- pred$fit
pred_sd <- sqrt(pred$se.fit^2 + (pred_prop * (1 - pred_prop)) / pred_data$NVotes)

pred_results <- data.frame(
  ID = pred_data$ID,
  PropLeave = pred_prop,
  SD = pred_sd
)

write.table(pred_results, "Group105_pred.dat", row.names=FALSE, col.names=FALSE)

