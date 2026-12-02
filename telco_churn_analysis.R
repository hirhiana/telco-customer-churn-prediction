#install.packages("corrplot")
#library(corrplot)
#install.packages("lsr")
#install.packages("caret")
#install.packages("pROC")
#install.packages("moments")


library(lsr)
library(ggplot2)
library(caret)
library(rpart)
library(rpart.plot)
library(e1071)
library(FNN)
library(pROC)
library(moments)


#==============================
#     1.DATA EXPORATION
#==============================

telco_df<- read.csv("Telco-Customer-Churn.csv")
telco_original <- telco_df

# ---1. Gender ---
# Gender Frequency distribution
gender.freq <- as.data.frame(table(telco_df$gender))
names(gender.freq)[1]<-"Gender"
# Relative Frequency Distribution
gender.freq$Rel.Freq <- gender.freq$Freq / sum(gender.freq$Freq)
# Percent Frequency Distribution
gender.freq$Pct.Freq <- 100.00 * gender.freq$Rel.Freq
gender.freq

# Bar chart
barplot(gender.freq$Freq, names.arg = gender.freq$Gender,
        xlab = "Gender", ylab = "Frequency", main = "Bar Chart of Gender Distribution",
        col = c("lightpink", "lightblue"))

# ---2. SeniorCitizen ---
# SeniorCitizen Frequency distribution
SeniorCitizen.freq <- as.data.frame(table(telco_df$SeniorCitizen))
names(SeniorCitizen.freq)[1]<-"Senior Citizen"
# Relative Frequency Distribution
SeniorCitizen.freq$Rel.Freq <- SeniorCitizen.freq$Freq / sum(SeniorCitizen.freq$Freq)
# Percent Frequency Distribution
SeniorCitizen.freq$Pct.Freq <- 100.00 * SeniorCitizen.freq$Rel.Freq
SeniorCitizen.freq

# Pie chart
pie(SeniorCitizen.freq$Freq, main = "Pie Chart of Senior Citizen Distribution",
    labels = paste(as.character(SeniorCitizen.freq[,1]), " (", round(SeniorCitizen.freq$Pct.Freq,2), "%)", sep = ""),
    col = c("lightgreen", "darkgreen"))

# ---3. Partner ---
# Partner Frequency distribution
partner.freq <- as.data.frame(table(telco_df$Partner))
names(partner.freq)[1]<-"Partner"
# Relative Frequency Distribution
partner.freq$Rel.Freq <- partner.freq$Freq / sum(partner.freq$Freq)
# Percent Frequency Distribution
partner.freq$Pct.Freq <- 100.00 * partner.freq$Rel.Freq
partner.freq

# Bar chart
barplot(partner.freq$Freq, names.arg = partner.freq$Partner,
        xlab = "Partner", ylab = "Frequency", main = "Bar Chart of Customers with and without Partners",
        col = c("lightyellow", "orange"))

# ---4. Dependents ---
# Dependents Frequency distribution
Dependents.freq <- as.data.frame(table(telco_df$Dependents))
names(Dependents.freq)[1]<-"Dependents"
# Relative Frequency Distribution
Dependents.freq$Rel.Freq <- Dependents.freq$Freq / sum(Dependents.freq$Freq)
# Percent Frequency Distribution
Dependents.freq$Pct.Freq <- 100.00 * Dependents.freq$Rel.Freq
Dependents.freq

# Pie chart
pie(Dependents.freq$Freq, main = "Pie Chart of Customers with and without Dependents ",
    labels = paste(as.character(Dependents.freq[,1]), " (", round(Dependents.freq$Pct.Freq,2), "%)", sep = ""),
    col = c("lightblue", "darkblue"))

# ---5. Tenuare ---

tenure_summary <- data.frame(
  Variable = "tenure",
  Mean = mean(telco_df$tenure, na.rm = TRUE),
  Median = median(telco_df$tenure, na.rm = TRUE),
  First_Quartile = quantile(telco_df$tenure, 0.25, na.rm = TRUE),
  Second_Quartile = quantile(telco_df$tenure, 0.50, na.rm = TRUE),
  Third_Quartile = quantile(telco_df$tenure, 0.75, na.rm = TRUE),
  Minimum = min(telco_df$tenure, na.rm = TRUE),
  Maximum = max(telco_df$tenure, na.rm = TRUE),
  Standard_Deviation = sd(telco_df$tenure, na.rm = TRUE),
  Skewness = skewness(telco_df$tenure, na.rm = TRUE)
)
tenure_summary
# Histogram
uniform_theme <- theme(
  panel.background = element_rect(fill = "white"),
  panel.grid.major = element_blank(),
  panel.grid.minor = element_blank(),
  plot.title = element_text(hjust = 0.5, face = "bold"),
  axis.text.x = element_text(angle = 45, hjust = 1)
)
ggplot(telco_df, aes(x = tenure)) +
  geom_bar(fill = "steelblue") +
  labs(title = "Bar Graph for Distribution of Customer Tenure",
       x = "Tenure (Months)",
       y = "Number of Customers") +
  uniform_theme

# ---6. Contract ---

contract_freq <- table(telco_df$Contract)
contract_rel <- prop.table(contract_freq)
contract_cum <- cumsum(contract_freq)
contract_pct <- prop.table(contract_freq) * 100

contract_table <- data.frame(
  Variable = "Contract",
  Subcategories = names(contract_freq),
  Frequency_Distribution = as.vector(contract_freq),
  Relative_Frequency_Distribution = round(as.vector(contract_rel),3),
  Cumulative_Frequency = as.vector(contract_cum),
  Percent_Frequency_Distribution = round(as.vector(contract_pct),1),
  Chart_Used_for_Visualization = "Bar Plot"
)
contract_table
# Bar chart
ggplot(telco_df, aes(x = Contract)) +
  geom_bar(fill = "darkgreen") +
  labs(title = "Bar Graph for Distribution of Contracts",
       x = "Contract Type",
       y = "Number of Customers") +
  uniform_theme

# ---7. Paperless Billing ---

paperless_freq <- table(telco_df$PaperlessBilling)
paperless_rel <- prop.table(paperless_freq)
paperless_cum <- cumsum(paperless_freq)
paperless_pct <- prop.table(paperless_freq) * 100

paperless_table <- data.frame(
  Variable = "PaperlessBilling",
  Subcategories = names(paperless_freq),
  Frequency_Distribution = as.vector(paperless_freq),
  Relative_Frequency_Distribution = round(as.vector(paperless_rel),3),
  Cumulative_Frequency = as.vector(paperless_cum),
  Percent_Frequency_Distribution = round(as.vector(paperless_pct),1),
  Chart_Used_for_Visualization = "Bar Plot"
)
paperless_table
# Bar chart
ggplot(telco_df, aes(x = PaperlessBilling)) +
  geom_bar(fill = "purple") +
  labs(title = "Graph for Adoption of Paperless Billing Method",
       x = "Paperless Billing (Yes/No)",
       y = "Number of Customers") +
  uniform_theme


# --- 8. Payment Method ---

payment_freq <- table(telco_df$PaymentMethod)
payment_rel <- prop.table(payment_freq)
payment_cum <- cumsum(payment_freq)
payment_pct <- prop.table(payment_freq) * 100

payment_table <- data.frame(
  Variable = "PaymentMethod",
  Subcategories = names(payment_freq),
  Frequency_Distribution = as.vector(payment_freq),
  Relative_Frequency_Distribution = round(as.vector(payment_rel),3),
  Cumulative_Frequency = as.vector(payment_cum),
  Percent_Frequency_Distribution = round(as.vector(payment_pct),1),
  Chart_Used_for_Visualization = "Bar Plot"
)
payment_table
# Bart chart
ggplot(telco_df, aes(x = PaymentMethod)) +
  geom_bar(fill = "orange") +
  labs(title = "Graph for Distribution of Payment Methods",
       x = "Payment Method",
       y = "Number of Customers") +
  uniform_theme

# --- 9. MonthlyCharges ---

summary(telco_df$MonthlyCharges)
skewness(telco_df$MonthlyCharges)
sd(telco_df$MonthlyCharges)

# Histogram
hist(telco_df$MonthlyCharges,
     col = "lightblue",
     main = "Histogram of Monthly Charges",
     xlab = "Monthly Charges",
     ylab = "Frequency")

# --- 10. TotalCharges ---

summary(telco_df$TotalCharges)
skewness(telco_df$TotalCharges, na.rm = TRUE)

# Histogram
hist(telco_df$TotalCharges,
     col = "lightsalmon",
     main = "Histogram of Total Charges",
     xlab = "Total Charges",
     ylab = "Frequency")
sd(telco_df$TotalCharges, na.rm = TRUE)


# --- 11. PhoneService Frequency distribution ---

PhoneService.freq <- as.data.frame(table(telco_df$PhoneService))
names(PhoneService.freq)[1] <- "Phone_Service"
PhoneService.freq$Rel.Freq <- PhoneService.freq$Freq / sum(PhoneService.freq$Freq)
PhoneService.freq$Pct.Freq <- 100 * PhoneService.freq$Rel.Freq
PhoneService.freq

# Bar chart
barplot(PhoneService.freq$Freq,
        names.arg = PhoneService.freq$Phone_Service,
        col = c("lightsteelblue", "lightgreen"),
        main = "Bar Chart of Phone Service",
        ylab = "Frequency")


# ---12. MultipleLines Frequency distribution ---

MultipleLines.freq <- as.data.frame(table(telco_df$MultipleLines))
names(MultipleLines.freq)[1] <- "Multiple_Lines"
MultipleLines.freq$Rel.Freq <- MultipleLines.freq$Freq / sum(MultipleLines.freq$Freq)
MultipleLines.freq$Pct.Freq <- 100 * MultipleLines.freq$Rel.Freq
MultipleLines.freq

# Bar chart
barplot(MultipleLines.freq$Freq,
        names.arg = MultipleLines.freq$Multiple_Lines,
        col = c("lightsteelblue", "lightsalmon", "lightgreen"),
        main = "Bar Chart of Multiple Lines",
        ylab = "Frequency")

# ---13. Internet Service ---

freq <- table(telco_df$InternetService)
rel_freq <- prop.table(freq)
cum_freq <- cumsum(freq)
percent_freq <- rel_freq * 100

InternetService_summary <- data.frame(
  Subcategory = names(freq),
  Frequency = as.vector(freq),
  RelativeFrequency = round(as.vector(rel_freq), 3),
  CumulativeFrequency = as.vector(cum_freq),
  PercentFrequency = round(as.vector(percent_freq), 2)
)
InternetService_summary

# Bar chart
barplot(percent_freq,
        names.arg = names(freq),
        col = c("lightsteelblue", "lightsalmon", "lightgreen"),
        main = "Internet Service",
        ylab = "Percent")

# ---14. Online Security ---
freq <- table(telco_df$OnlineSecurity)
rel_freq <- prop.table(freq)
cum_freq <- cumsum(freq)
percent_freq <- rel_freq * 100

OnlineSecurity_summary <- data.frame(
  Subcategory = names(freq),
  Frequency = as.vector(freq),
  RelativeFrequency = round(as.vector(rel_freq), 3),
  CumulativeFrequency = as.vector(cum_freq),
  PercentFrequency = round(as.vector(percent_freq), 2)
)
OnlineSecurity_summary

# Bar chart
barplot(percent_freq,
        names.arg = names(freq),
        col = c("lightsteelblue", "lightsalmon", "lightgreen"),
        main = "Online Security",
        ylab = "Percent")

# ---15. Online Backup ---

freq <- table(telco_df$OnlineBackup)
rel_freq <- prop.table(freq)
cum_freq <- cumsum(freq)
percent_freq <- rel_freq * 100

OnlineBackup_summary <- data.frame(
  Subcategory = names(freq),
  Frequency = as.vector(freq),
  RelativeFrequency = round(as.vector(rel_freq), 3),
  CumulativeFrequency = as.vector(cum_freq),
  PercentFrequency = round(as.vector(percent_freq), 2)
)
OnlineBackup_summary
# Bar chart
barplot(percent_freq,
        names.arg = names(freq),
        col = c("lightsteelblue", "lightsalmon", "lightgreen"),
        main = "Online Backup",
        ylab = "Percent")


#--- 16. Device protection ---

freq <- table(telco_df$DeviceProtection)
rel_freq <- prop.table(freq)
cum_freq <- cumsum(freq)
percent_freq <- rel_freq * 100

DeviceProtection_summary <- data.frame(
  Subcategory = names(freq),
  Frequency = as.vector(freq),
  RelativeFrequency = round(as.vector(rel_freq), 3),
  CumulativeFrequency = as.vector(cum_freq),
  PercentFrequency = round(as.vector(percent_freq), 2)
)
DeviceProtection_summary
# Bar chart
barplot(percent_freq,
        names.arg = names(freq),
        col = c("lightsteelblue", "lightsalmon", "lightgreen"),
        main = "Device Protection",
        ylab = "Percent")

# --- 17.Tech support Frequency distribution ---

TechSupport.freq <- as.data.frame(table(telco_df$TechSupport))
names(TechSupport.freq)[1]<-"Tech_Support"
# Relative Frequency Distribution
TechSupport.freq$Rel.Freq <- TechSupport.freq$Freq / sum(TechSupport.freq$Freq)
# Percent Frequency Distribution
TechSupport.freq$Pct.Freq <- 100.00 * TechSupport.freq$Rel.Freq
TechSupport.freq

# Bar chart
barplot(TechSupport.freq$Pct.Freq,
        names.arg = TechSupport.freq$Tech_Support,
        col = c("lightsteelblue", "lightsalmon", "lightgreen"),
        main = "Tech Support Distribution",
        ylab = "Percent")

# --- 18. Streaming Movies support Frequency distribution ---

StreamingMovies.freq <- as.data.frame(table(telco_df$StreamingMovies))
names(StreamingMovies.freq)[1]<-"Streaming_Movies"
# Relative Frequency Distribution
StreamingMovies.freq$Rel.Freq <- StreamingMovies.freq$Freq / sum(StreamingMovies.freq$Freq)
# Percent Frequency Distribution
StreamingMovies.freq$Pct.Freq <- 100.00 * StreamingMovies.freq$Rel.Freq
StreamingMovies.freq
# Bar chart
barplot(StreamingMovies.freq$Pct.Freq,
        names.arg = StreamingMovies.freq$Streaming_Movies,
        col = c("lightsteelblue", "lightsalmon", "lightgreen"),
        main = "Streaming Movies",
        ylab = "Percent")

# --- 19. Streaming TV support Frequency distribution ---
StreamingTV.freq <- as.data.frame(table(telco_df$StreamingTV))
names(StreamingTV.freq)[1]<-"Streaming_TV"
# Relative Frequency Distribution
StreamingTV.freq$Rel.Freq <- StreamingTV.freq$Freq / sum(StreamingTV.freq$Freq)
# Percent Frequency Distribution
StreamingTV.freq$Pct.Freq <- 100.00 * StreamingTV.freq$Rel.Freq
StreamingTV.freq
# Bar chart
barplot(StreamingTV.freq$Pct.Freq,
        names.arg = StreamingTV.freq$Streaming_TV,
        col = c("lightsteelblue", "lightsalmon", "lightgreen"),
        main = "Streaming TV",
        ylab = "Percent")


#--- 20. Churn Frequency distribution ---

Churn.freq <- as.data.frame(table(telco_df$Churn))
names(Churn.freq)[1]<-"Churn"
# Relative Frequency Distribution
Churn.freq$Rel.Freq <- Churn.freq$Freq / sum(Churn.freq$Freq)
# Percent Frequency Distribution
Churn.freq$Pct.Freq <- 100.00 * Churn.freq$Rel.Freq
Churn.freq
# Bar chart
barplot(Churn.freq$Pct.Freq,
        names.arg = Churn.freq$Churn,
        col = c("lightsteelblue", "lightgreen"),
        main = "Churn",
        ylab = "Percent")

#=======================================
#      1.2 VARIABLES RELATIONSHIP

# Relationship between churn and all variables

str(telco_df)                                 # check what type are the variable
telco_df$Churn <- as.factor(telco_df$Churn)   # convert 'churn' variables as a factor
is.factor(telco_df$Churn)
cat_vars <- telco_df[sapply(telco_df, is.factor) | sapply(telco_df, is.character)]   # Select only the variables that are factor or character
cat_vars <- cat_vars[, names(cat_vars) != "Churn"]                                   # Took out from the list the target variables
results <- sapply(names(cat_vars), function(var) {         # create a function to iterate (loop) inside the cramersV() function..
  cramersV(telco_df[[var]], telco_df$Churn)                #..to get a measure of strength of association
})

results


#  Tenure vs Total Charges

plot(telco_df$tenure, telco_df$TotalCharges,
     main = "Tenure vs Total Charges",
     xlab = "Tenure",
     ylab = "Total Charges",
     pch = 16,
     col = "steelblue")


#  Tenure by Contract Type

boxplot(tenure ~ Contract, data = telco_df,
        main = "Tenure by Contract Type",
        xlab = "Contract",
        ylab = "Tenure",
        col = c("lightblue", "lightgreen", "lightpink"))



#  Proportion of Churn by Contract

churn_contract_prop <- prop.table(table(telco_df$Contract, telco_df$Churn), margin = 1) # Create table of proportions by Contract
churn_contract_prop     # Display proportions
# Plot grouped bar chart
barplot(t(churn_contract_prop),
        beside = TRUE,
        col = c("lightblue", "salmon"),
        main = "Proportion of Churn by Contract",
        xlab = "Contract",
        ylab = "Proportion",
        legend.text = rownames(t(churn_contract_prop)),
        args.legend = list(x = "topright"))

#  Online Security and Internet Service
table_IS_OS <- table(telco_df$InternetService, telco_df$OnlineSecurity)
prop_table <- prop.table(table_IS_OS, margin = 1) * 100
par(mar = c(5, 5, 4, 2))

barplot(prop_table,
        beside = TRUE,
        col = c("lightsteelblue", "lightsalmon", "lightgreen"),
        main = "The relationship of Online Security and Internet Service",
        ylab = "Percentage",
        names.arg = rownames(prop_table),
        legend.text = colnames(prop_table),
        args.legend = list(x = "topleft", bty = "n"),
        ylim = c(0, 100))


# Online Security and Online Backup
table_OS_OB <- table(telco_df$OnlineSecurity, telco_df$OnlineBackup)
prop_table <- prop.table(table_OS_OB, margin = 1) * 100
par(mar = c(5, 5, 4, 2))

barplot(prop_table,
        beside = TRUE,
        col = c("lightsteelblue", "lightsalmon", "lightgreen"),
        main = "The Relationship between Online Security and Online Backup",
        ylab = "Percentage",
        names.arg = rownames(prop_table),
        legend.text = colnames(prop_table),
        args.legend = list(x = "topleft", bty = "n"),
        ylim = c(0, 100))

# Churn and Internet Service
table_churn_IS <- table(telco_df$InternetService, telco_df$Churn)
prop_churn_IS <- prop.table(table_churn_IS, 1) * 100

barplot(t(prop_churn_IS),
        beside = TRUE,
        col = c("lightsteelblue", "lightgreen"),
        main = "The relationship of Churn and Internet Service",
        ylab = "Percentage",
        names.arg = rownames(prop_churn_IS),
        legend.text = colnames(prop_churn_IS),
        args.legend = list(x = "topleft", bty = "n"),
        ylim = c(0,100))

# Internet Service and Add-on Services

table_IS_OS <- table(telco_df$InternetService, telco_df$OnlineSecurity)
table_IS_OB <- table(telco_df$InternetService, telco_df$OnlineBackup)
table_IS_DP <- table(telco_df$InternetService, telco_df$DeviceProtection)

prop_IS_OS <- prop.table(table_IS_OS, 1) * 100
prop_IS_OB <- prop.table(table_IS_OB, 1) * 100
prop_IS_DP <- prop.table(table_IS_DP, 1) * 100

prop_yes <- data.frame(
  InternetService = rownames(prop_IS_OS),
  OnlineSecurity = round(prop_IS_OS[, "Yes"], 1),
  OnlineBackup = round(prop_IS_OB[, "Yes"], 1),
  DeviceProtection = round(prop_IS_DP[, "Yes"], 1)
)
print(prop_yes)

# Tech sopport vs streaming TV

ts_st_table <- table(telco_df$TechSupport, telco_df$StreamingTV)  # Contingency table
ts_st_table
prop.table(ts_st_table, margin = 1)    # Row proportions
chisq.test(ts_st_table)                # Chi-square test
# Visualization
ggplot(telco_df, aes(x = TechSupport, fill = StreamingTV)) +
  geom_bar(position = "fill") +
  labs(title = "TechSupport vs StreamingTV",
       y = "Proportion") +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5))


# Device Protection vs Contract

dp_ct_table <- table(telco_df$DeviceProtection, telco_df$Contract)     # Contingency table
dp_ct_table
prop.table(dp_ct_table, margin = 1)      # Row proportions
chisq.test(dp_ct_table)                  # Chi-square test

# Visualization
ggplot(telco_df, aes(x = DeviceProtection, fill = Contract)) +
  geom_bar(position = "fill") +
  labs(title = "Device Protection vs Contract Type",
       y = "Proportion") +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5))



# ====================================
#       2. DATA PREPROCESSING
# ====================================

# Data load
telco_df$customerID <- NULL               # delated column of customer ID

# Look for missing values
colSums(is.na(telco_df))
sum(is.na(telco_df$TotalCharges))
summary(telco_df$TotalCharges)
telco_df <- na.omit(telco_df)             # removed missing values
colSums(is.na(telco_df))                  # check data is complete, with out missing value
sum(is.na(telco_df))

#  checking for Outliers
Q1 <- quantile(telco_df$MonthlyCharges, 0.25)     #  Outliers Montly Charges
Q3 <- quantile(telco_df$MonthlyCharges, 0.75)
IQR_val <- IQR(telco_df$MonthlyCharges)
lower <- Q1 - 1.5 * IQR_val
upper <- Q3 + 1.5 * IQR_val

sum(telco_df$MonthlyCharges < lower |
      telco_df$MonthlyCharges > upper)

Q1 <- quantile(telco_df$TotalCharges, 0.25)       #   Outliers Total Charges
Q3 <- quantile(telco_df$TotalCharges, 0.75)
IQR_val <- IQR(telco_df$TotalCharges)
lower <- Q1 - 1.5 * IQR_val
upper <- Q3 + 1.5 * IQR_val

sum(telco_df$TotalCharges < lower |
      telco_df$TotalCharges > upper)

telco_df$Churn <- factor(telco_df$Churn, levels = c("No", "Yes"))

#==========================================
#      3. DATA AND DIMENSION REDUCTION
#==========================================

# 3.1 Create separate dataset for this section only
telco_cluster_df <- telco_df

# 3.2 Convert categorical variables to factor
char_cols <- sapply(telco_cluster_df, is.character)
telco_cluster_df[char_cols] <- lapply(telco_cluster_df[char_cols], as.factor)

# Make sure Churn has correct order
telco_cluster_df$Churn <- factor(telco_cluster_df$Churn, levels = c("No", "Yes"))

# 3.3 Create a separate clustering dataset
cluster_df <- telco_cluster_df

# Make sure TotalCharges is numeric
cluster_df$TotalCharges <- as.numeric(cluster_df$TotalCharges)

# Keep only variables for clustering
cluster_data <- cluster_df[, c("tenure", "TotalCharges")]

# Remove possible missing values only in clustering section
keep_rows <- complete.cases(cluster_data)

cluster_df <- cluster_df[keep_rows, ]
telco_cluster_df <- telco_cluster_df[keep_rows, ]
cluster_data <- cluster_data[keep_rows, ]

# 3.4 Scale clustering variables
cluster_scaled <- scale(cluster_data)

# 3.5 Run k-means clustering
set.seed(100)
kmeans_model <- kmeans(cluster_scaled, centers = 3)

# 3.6 Add cluster labels
cluster_df$cluster <- as.factor(kmeans_model$cluster)

# Add cluster to separate modeling dataset
telco_cluster_df$cluster <- cluster_df$cluster

# 3.7 Visualize clusters
plot(cluster_df$tenure,
     cluster_df$TotalCharges,
     col = cluster_df$cluster,
     pch = 16,
     xlab = "Tenure",
     ylab = "Total Charges",
     main = "Customer Clusters")

# 3.8 Understand cluster sizes
table(telco_cluster_df$cluster)

# 3.9 Understand cluster profiles
aggregate(telco_cluster_df[, c("tenure", "TotalCharges")],
          by = list(Cluster = telco_cluster_df$cluster),
          mean)

# 3.10 Churn distribution by cluster
table(telco_cluster_df$cluster, telco_cluster_df$Churn)

# 3.11 Churn percentage by cluster
round(prop.table(table(telco_cluster_df$cluster, telco_cluster_df$Churn), 1) * 100, 2)

# 3.12 Split data AFTER adding cluster
set.seed(100)
n <- nrow(telco_cluster_df)
train_idx <- sample(1:n, size = 0.7 * n)

train_cluster <- telco_cluster_df[train_idx, ]
valid_cluster <- telco_cluster_df[-train_idx, ]

# 3.13 Dimension reduction: selected variables based on domain knowledge
reduced_formula <- Churn ~ SeniorCitizen + Dependents + tenure + MultipleLines +
  InternetService + OnlineSecurity + TechSupport + StreamingTV +
  StreamingMovies + Contract + PaperlessBilling + PaymentMethod +
  MonthlyCharges + TotalCharges

# 3.14 Build separate models by cluster
model_c1 <- glm(reduced_formula,
                data = train_cluster[train_cluster$cluster == 1, ],
                family = binomial)

model_c2 <- glm(reduced_formula,
                data = train_cluster[train_cluster$cluster == 2, ],
                family = binomial)

model_c3 <- glm(reduced_formula,
                data = train_cluster[train_cluster$cluster == 3, ],
                family = binomial)

# 3.15 Validation data by cluster
valid_c1 <- valid_cluster[valid_cluster$cluster == 1, ]
valid_c2 <- valid_cluster[valid_cluster$cluster == 2, ]
valid_c3 <- valid_cluster[valid_cluster$cluster == 3, ]

# 3.16 Predict churn probabilities
pred_c1 <- predict(model_c1, valid_c1, type = "response")
pred_c2 <- predict(model_c2, valid_c2, type = "response")
pred_c3 <- predict(model_c3, valid_c3, type = "response")

# 3.17 Convert probabilities into Yes/No classes
class_c1 <- factor(ifelse(pred_c1 >= 0.5, "Yes", "No"),
                   levels = c("No", "Yes"))

class_c2 <- factor(ifelse(pred_c2 >= 0.5, "Yes", "No"),
                   levels = c("No", "Yes"))

class_c3 <- factor(ifelse(pred_c3 >= 0.5, "Yes", "No"),
                   levels = c("No", "Yes"))

# 3.18 Evaluate models
confusionMatrix(class_c1, valid_c1$Churn, positive = "Yes")
confusionMatrix(class_c2, valid_c2$Churn, positive = "Yes")
confusionMatrix(class_c3, valid_c3$Churn, positive = "Yes")

#=================================
#         4. PARTITION DATA
#=================================

# 10 fold cross validation
n<- nrow(telco_df)

# 3. Partition row numbers
k<- 10                                     # number folds
fold.size <- floor(dim(telco_df)[1]/10)  # size folds
remainder<- n %% k
all.rows<- as.integer(row.names(telco_df))  # Rows IDs
set.seed(88)

folds<- vector("list",k)             # For loop
remaining.rows<- all.rows            # pool of left IDs rows
for (i in 1:k) {

  if ( i <= remainder) {
    size.i <-fold.size + 1
  } else {
    size.i <- fold.size
  }

  folds[[i]] <- sample(remaining.rows, size.i)      # place the sample of IDs rows in each fold

  remaining.rows <- setdiff(remaining.rows, folds[[i]])   # make sure you don't overlap IDs rows
}
# 4. Partition of the dataset
subsets <- vector("list",k )            # create empty vectors
for (i in 1:k) {                        # fill up the vectors, with the data set Ids rows into data frame subsets
  subsets[[i]]<- telco_df[folds[[i]],  ]
}

# 5. Display number of observation
logit.train.results <- data.frame()
logit.valid.results <- data.frame()
tree.train.results <- data.frame()
tree.valid.results <- data.frame()
kn.train.results <-data.frame()
kn.valid.results <- data.frame()



for (i in 1:k) {
  cat("Number of observations in subset", i, "=", nrow(subsets[[i]]), "\n")
}

logit.auc <- c()
all.valid.prob <- c()
all.valid.actual <- c()

tree.auc <- c()
all.tree.prob <- c()

kn.auc <- c()
all.kn.prob <- c()
all.kn.actual <- c()

for (i in 1:k) {

  # validation fold
  valid.rows <- folds[[i]]

  # training folds
  train.rows <- c()
  for (j in 1:k) {
    if (j != i) {
      train.rows <- union(train.rows, folds[[j]])
    }
  }
  # Datasets

  train.df <- telco_df[train.rows, ]
  valid.df <- telco_df[valid.rows, ]


#======================================================
#         5 AND 6.  MODEL BULDING AND EVALUATION
#======================================================

  ## First model Logistic regresion applying stepwise Method
  logit.reg.null <- glm(Churn ~ 1, data = train.df, family = "binomial")
  logit.reg.all <- glm(Churn ~ ., data = train.df, family = "binomial")

  logit.reg.stepwise <- step(logit.reg.null,
                             scope = list(lower = logit.reg.null, upper = logit.reg.all),
                             direction = "both")
  # Predicted probabilities
  train.prob <- predict(logit.reg.stepwise, train.df, type = "response")
  train.class <- ifelse(train.prob >= 0.3, "Yes", "No")

  valid.prob <- predict(logit.reg.stepwise, valid.df, type = "response")
  valid.class <- ifelse(valid.prob >= 0.3, "Yes", "No")

  # ROC and AUC for this fold
  roc.obj <- roc(valid.df$Churn, valid.prob, levels = c("No", "Yes"))
  auc.value <- auc(roc.obj)

  logit.auc <- c(logit.auc, auc.value)

  all.valid.prob <- c(all.valid.prob, valid.prob)
  all.valid.actual <- c(all.valid.actual, as.character(valid.df$Churn))

  # Convert to factor with same levels as target
  train.class <- factor(train.class, levels = levels(train.df$Churn))
  valid.class <- factor(valid.class, levels = levels(valid.df$Churn))

  # Confusion matrix
  cm.train<- confusionMatrix(train.class, train.df$Churn, positive = "Yes")
  cm.valid<- confusionMatrix(valid.class, valid.df$Churn, positive = "Yes")

  # save training metrics with rbind
  logit.train.results <- rbind(logit.train.results,
                               data.frame(
                                 Fold = i,
                                 Accuracy = as.numeric(cm.train$overall["Accuracy"]),
                                 Sensitivity = as.numeric(cm.train$byClass["Sensitivity"]),
                                 Specificity = as.numeric(cm.train$byClass["Specificity"]),
                                 Precision = as.numeric(cm.train$byClass["Pos Pred Value"]),
                                 FDR = 1 - as.numeric(cm.train$byClass["Pos Pred Value"]),
                                 FOR = 1 - as.numeric(cm.train$byClass["Neg Pred Value"])
                               ))
  # save validation metrics with rbind
  logit.valid.results <- rbind(logit.valid.results,
                               data.frame(
                                 Fold = i,
                                 Accuracy = as.numeric(cm.valid$overall["Accuracy"]),
                                 Sensitivity = as.numeric(cm.valid$byClass["Sensitivity"]),
                                 Specificity = as.numeric(cm.valid$byClass["Specificity"]),
                                 Precision = as.numeric(cm.valid$byClass["Pos Pred Value"]),
                                 FDR = 1 - as.numeric(cm.valid$byClass["Pos Pred Value"]),
                                 FOR = 1 - as.numeric(cm.valid$byClass["Neg Pred Value"])
                               ))


  ## Second model Decision Tree
  churn.default.ct <- rpart(
    Churn ~ .,
    data = train.df,
    method = "class",
    control = rpart.control(xval = 10)
  )

  # predictions
  churn.default.ct.pred.train <- predict(churn.default.ct, train.df, type = "class")
  churn.default.ct.pred.valid <- predict(churn.default.ct, valid.df, type = "class")
  # ROC curve Decision Tree
  tree.prob <- predict(churn.default.ct, valid.df, type = "prob")[, "Yes"]
  roc.tree <- roc(valid.df$Churn, tree.prob, levels = c("No", "Yes"))
  tree.auc <- c(tree.auc, auc(roc.tree))
  all.tree.prob <- c(all.tree.prob, tree.prob)

  # confusion matrix
  cm.train.tree <- confusionMatrix(
    churn.default.ct.pred.train,
    train.df$Churn,
    positive = "Yes"
  )

  cm.valid.tree <- confusionMatrix(
    churn.default.ct.pred.valid,
    valid.df$Churn,
    positive = "Yes"
  )

  # save tree training results
  tree.train.results <- rbind(
    tree.train.results,
    data.frame(
      Fold = i,
      Accuracy = as.numeric(cm.train.tree$overall["Accuracy"]),
      Sensitivity = as.numeric(cm.train.tree$byClass["Sensitivity"]),
      Specificity = as.numeric(cm.train.tree$byClass["Specificity"]),
      Precision = as.numeric(cm.train.tree$byClass["Pos Pred Value"]),
      FDR = 1 - as.numeric(cm.train.tree$byClass["Pos Pred Value"]),
      FOR = 1 - as.numeric(cm.train.tree$byClass["Neg Pred Value"])
    )
  )

  # save tree validation results
  tree.valid.results <- rbind(
    tree.valid.results,
    data.frame(
      Fold = i,
      Accuracy = as.numeric(cm.valid.tree$overall["Accuracy"]),
      Sensitivity = as.numeric(cm.valid.tree$byClass["Sensitivity"]),
      Specificity = as.numeric(cm.valid.tree$byClass["Specificity"]),
      Precision = as.numeric(cm.valid.tree$byClass["Pos Pred Value"]),
      FDR = 1 - as.numeric(cm.valid.tree$byClass["Pos Pred Value"]),
      FOR = 1 - as.numeric(cm.valid.tree$byClass["Neg Pred Value"])
    )
  )



  ## Third model kNN
  train.df$Churn <- factor(train.df$Churn, levels = c("Yes", "No"))
  valid.df$Churn <- factor(valid.df$Churn, levels = c("Yes", "No"))

  # Convert character predictors in the CURRENT fold data
  char.cols.train <- sapply(train.df, is.character)
  char.cols.valid <- sapply(valid.df, is.character)

  train.df[, char.cols.train] <- lapply(train.df[, char.cols.train, drop = FALSE], factor)
  valid.df[, char.cols.valid] <- lapply(valid.df[, char.cols.valid, drop = FALSE], factor)

  # Keep predictors only
  train.pred <- subset(train.df, select = -Churn)
  valid.pred <- subset(valid.df, select = -Churn)

  # Remove rows with NA from training and validation for kNN part
  keep.train <- complete.cases(train.pred) & !is.na(train.df$Churn)
  keep.valid <- complete.cases(valid.pred) & !is.na(valid.df$Churn)

  train.pred <- train.pred[keep.train, , drop = FALSE]
  valid.pred <- valid.pred[keep.valid, , drop = FALSE]

  train.churn <- train.df$Churn[keep.train]
  valid.churn <- valid.df$Churn[keep.valid]

  # Dummy variables from training predictors only
  dummy <- dummyVars(~ ., data = train.pred)

  train.x <- as.data.frame(predict(dummy, newdata = train.pred))
  valid.x <- as.data.frame(predict(dummy, newdata = valid.pred))

  # Remove any columns with NA created during dummy coding
  keep.cols <- colSums(is.na(train.x)) == 0
  train.x <- train.x[, keep.cols, drop = FALSE]
  valid.x <- valid.x[, names(train.x), drop = FALSE]

  # Remove rows with NA in valid.x if unseen levels created them
  keep.valid2 <- complete.cases(valid.x)
  valid.x <- valid.x[keep.valid2, , drop = FALSE]
  valid.churn <- valid.churn[keep.valid2]

  # Remove near-zero variance columns
  nzv <- nearZeroVar(train.x)
  if(length(nzv) > 0){
    train.x <- train.x[, -nzv, drop = FALSE]
    valid.x <- valid.x[, colnames(train.x), drop = FALSE]
  }

  # Normalize
  norm.values <- preProcess(train.x, method = c("center", "scale"))
  norm.train.x <- predict(norm.values, train.x)
  norm.valid.x <- predict(norm.values, valid.x)


  # Run kNN
  train.pred.kn <- knn(train = norm.train.x, test = norm.train.x,
                       cl = train.churn, k = 9)

  valid.pred.kn <- knn(train = norm.train.x, test = norm.valid.x,
                       cl = train.churn, k = 9, prob = TRUE)

  # ROC curve kNN
  knn.prob <- attr(valid.pred.kn, "prob")
  knn.prob.yes <- ifelse(valid.pred.kn == "Yes", knn.prob, 1 - knn.prob)
  roc.knn <- roc(valid.churn, knn.prob.yes, levels = c("No", "Yes"))
  kn.auc <- c(kn.auc, auc(roc.knn))
  all.kn.prob <- c(all.kn.prob, knn.prob.yes)
  all.kn.actual <- c(all.kn.actual, as.character(valid.churn))

  # Confusion matrix
  cm.train.pred.kn <- confusionMatrix(
    factor(train.pred.kn, levels = c("Yes", "No")),
    factor(train.churn, levels = c("Yes", "No")),
    positive = "Yes"
  )

  cm.valid.pred.kn <- confusionMatrix(
    factor(valid.pred.kn, levels = c("Yes", "No")),
    factor(valid.churn, levels = c("Yes", "No")),
    positive = "Yes"
  )
  # save kNN training results
  kn.train.results <- rbind(
    kn.train.results,
    data.frame(
      Fold = i,
      Accuracy = as.numeric(cm.train.pred.kn$overall["Accuracy"]),
      Sensitivity = as.numeric(cm.train.pred.kn$byClass["Sensitivity"]),
      Specificity = as.numeric(cm.train.pred.kn$byClass["Specificity"]),
      Precision = as.numeric(cm.train.pred.kn$byClass["Pos Pred Value"]),
      FDR = 1 - as.numeric(cm.train.pred.kn$byClass["Pos Pred Value"]),
      FOR = 1 - as.numeric(cm.train.pred.kn$byClass["Neg Pred Value"])
    )
  )

  # save kNN validation results
  kn.valid.results <- rbind(
    kn.valid.results,
    data.frame(
      Fold = i,
      Accuracy = as.numeric(cm.valid.pred.kn$overall["Accuracy"]),
      Sensitivity = as.numeric(cm.valid.pred.kn$byClass["Sensitivity"]),
      Specificity = as.numeric(cm.valid.pred.kn$byClass["Specificity"]),
      Precision = as.numeric(cm.valid.pred.kn$byClass["Pos Pred Value"]),
      FDR = 1 - as.numeric(cm.valid.pred.kn$byClass["Pos Pred Value"]),
      FOR = 1 - as.numeric(cm.valid.pred.kn$byClass["Neg Pred Value"])
    )
  )

}


# Show results
logit.train.results
logit.valid.results

tree.train.results
tree.valid.results

kn.train.results
kn.valid.results


# Summary of three models
colMeans(logit.valid.results[,-1])
colMeans(tree.valid.results[,-1])
colMeans(kn.valid.results[,-1])

# Logistic ROC
roc.logit <- roc(all.valid.actual, all.valid.prob, levels = c("No", "Yes"))

# Tree ROC
roc.tree.final <- roc(all.valid.actual, all.tree.prob, levels = c("No", "Yes"))

# kNN ROC
roc.knn.final <- roc(all.kn.actual, all.kn.prob, levels = c("No", "Yes"))

plot(roc.logit, col = "blue", lwd = 2, main = "ROC Comparison")
plot(roc.tree.final, col = "red", lwd = 2, add = TRUE)
plot(roc.knn.final, col = "green", lwd = 2, add = TRUE)

abline(a = 0, b = 1, lty = 2, col = "gray")

legend("bottomright",
       legend = c("Logistic", "Decision Tree", "kNN"),
       col = c("blue", "red", "green"),
       lwd = 2)

# AUC summary
mean(logit.auc)
mean(tree.auc)
mean(kn.auc)

## Lift chart Logistic ans Decision Tree Model
lift.df.lt <- data.frame(
  Churn = factor(all.valid.actual, levels = c("Yes", "No")),
  Logistic = all.valid.prob,
  DecisionTree = all.tree.prob
)
lift.obj.lt <- lift(Churn ~ Logistic + DecisionTree,
                    data = lift.df.lt,
                    class = "Yes")
plot(lift.obj.lt, main = "Lift Chart - Logistic and Decision Tree")

# Lift chart kNN Model
lift.df.kn <- data.frame(
  Churn = factor(all.kn.actual, levels = c("Yes", "No")),
  kNN = all.kn.prob
)
lift.obj.kn <- lift(Churn ~ kNN,
                    data = lift.df.kn,
                    class = "Yes")
plot(lift.obj.kn, main = "Lift Chart - kNN")

