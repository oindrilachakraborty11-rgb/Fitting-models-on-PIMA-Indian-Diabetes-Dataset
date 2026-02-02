#knn regression 

# Load necessary libraries
library(readr)
library(caret)
library(FNN)
library(ggplot2)

# Load the dataset
data <- read_csv("diabetes.csv")

# Split into features and target
X <- data[, -which(names(data) == "Outcome")]
y <- data$Outcome

# Split into training and test sets
set.seed(123)
trainIndex <- createDataPartition(y, p = 0.8, list = FALSE)
X_train <- X[trainIndex, ]
X_test <- X[-trainIndex, ]
y_train <- y[trainIndex]
y_test <- y[-trainIndex]
# Normalize the features
preProc <- preProcess(X_train, method = c("center", "scale"))
X_train_scaled <- predict(preProc, X_train)
X_test_scaled <- predict(preProc, X_test)

# Apply KNN Regression with k = 5
knn_pred <- knn.reg(train = X_train_scaled, test = X_test_scaled, y = y_train, k = 5)$pred

# Evaluate performance
mse <- mean((y_test - knn_pred)^2)
r2 <- 1 - sum((y_test - knn_pred)^2) / sum((y_test - mean(y_test))^2)

cat("MSE:", mse, "\nR-squared:", r2, "\n")

# Plot predicted vs actual
df_plot <- data.frame(Actual = y_test, Predicted = knn_pred)

ggplot(df_plot, aes(x = Actual, y = Predicted)) +
  geom_point(color = "darkblue", alpha = 0.6) +
  geom_smooth(method = "lm", se = FALSE, color = "red") +
  labs(title = "KNN Regression: Actual vs Predicted",
       x = "Actual Outcome",
       y = "Predicted Outcome") +
  theme_minimal()



#knn regression in train and test loop

# Load necessary libraries
library(readr)
library(caret)
library(FNN)

# Load the dataset
data <- read_csv("diabetes.csv")

# Split into features and target
X <- data[, -which(names(data) == "Outcome")]
y <- data$Outcome

# Initialize result vectors
mse_vec <- numeric()
r2_vec <- numeric()

# Run loop over multiple random train-test splits
set.seed(123)
for (i in 1:10) {
  # Train/test split
  trainIndex <- createDataPartition(y, p = 0.8, list = FALSE)
  X_train <- X[trainIndex, ]
  X_test <- X[-trainIndex, ]
  y_train <- y[trainIndex]
  y_test <- y[-trainIndex]
  
  # Standardize features
  preProc <- preProcess(X_train, method = c("center", "scale"))
  X_train_scaled <- predict(preProc, X_train)
  X_test_scaled <- predict(preProc, X_test)
  
  # Fit KNN regression model
  knn_pred <- knn.reg(train = X_train_scaled, test = X_test_scaled, y = y_train, k = 5)$pred
  
  # Calculate metrics
  mse <- mean((y_test - knn_pred)^2)
  r2 <- 1 - sum((y_test - knn_pred)^2) / sum((y_test - mean(y_test))^2)
  
  # Store results
  mse_vec <- c(mse_vec, mse)
  r2_vec <- c(r2_vec, r2)
}

# Print average performance
cat("Average MSE over 10 runs:", mean(mse_vec), "\n")
cat("Average R² over 10 runs:", mean(r2_vec), "\n")

#knn regression in loop
# Load required libraries
library(readr)
library(caret)
library(FNN)
library(ggplot2)

# Load the dataset
data <- read_csv("diabetes.csv")

# Separate features and target
X <- data[, -which(names(data) == "Outcome")]
y <- data$Outcome

# Set up storage for results
set.seed(123)
n_iter <- 10  # Number of iterations
results <- data.frame(Iteration = 1:n_iter, MSE = NA, R2 = NA)

# Repeat train/test split and evaluation
for (i in 1:n_iter) {
  # Split the data
  trainIndex <- createDataPartition(y, p = 0.8, list = FALSE)
  X_train <- X[trainIndex, ]
  X_test <- X[-trainIndex, ]
  y_train <- y[trainIndex]
  y_test <- y[-trainIndex]
  
  # Normalize features
  preProc <- preProcess(X_train, method = c("center", "scale"))
  X_train_scaled <- predict(preProc, X_train)
  X_test_scaled <- predict(preProc, X_test)
  
  # KNN Regression (k = 5)
  pred <- knn.reg(train = X_train_scaled, test = X_test_scaled, y = y_train, k = 5)$pred
  
  # Calculate MSE and R²
  mse <- mean((y_test - pred)^2)
  r2 <- 1 - sum((y_test - pred)^2) / sum((y_test - mean(y_test))^2)
  
  # Store results
  results$MSE[i] <- mse
  results$R2[i] <- r2
}

# Print average performance
cat("Average MSE over", n_iter, "runs:", mean(results$MSE), "\n")
cat("Average R² over", n_iter, "runs:", mean(results$R2), "\n")

# Optional: Plot results
ggplot(results, aes(x = Iteration)) +
  geom_line(aes(y = MSE), color = "red") +
  geom_line(aes(y = R2), color = "blue") +
  labs(title = "KNN Regression Performance Across Iterations",
       y = "Metric Value",
       x = "Iteration") +
  scale_y_continuous(sec.axis = sec_axis(~ ., name = "R² (blue) / MSE (red)")) +
  theme_minimal()

data=read.csv("C:\\Users\\OINDRILA CHAKRABORTY\\Desktop\\diabetes_data.csv")
data
data=read.csv("C:\\Users\\OINDRILA CHAKRABORTY\\Desktop\\diabetes_data.csv")
data
dim(data)
head(data)
tail(data)
DPF=data[,7]
DPF
x1=data[,1]
x2=data[,2]
x3=data[,3]
x4=data[,4]
x5=data[,5]
x6=data[,6]
x7=data[,8]
Outcome<-data[,9]
model_1=lm(DPF~x1+x2+x3+x4+x5+x6+x7)
summary(model_1)
model_1_5<-lm(DPF~x2+x4+x4+x5+x7)
plot(x5)
model_2<-lm(DPF~x1+x2+x3+x4+x6+x7)
summary(model_2)
cor(cbind(x1,x2,x3,x4,x5,x6,x7))
cor(DPF,x1)
[1] -0.03352267
cor(DPF,x2)
[1] 0.1373373
cor(DPF,x3)
[1] 0.04126495
cor(DPF,x5)
[1] 0.1850709
DATA=data.frame(data)
boxplot(DATA$Pregnancies,col="red",main="pregnancies")
model_1$coefficients
summary(model_1)$coefficients
boxplot(DATA$glucose,col="blue",main="glucose")
scatter_matrix=ggpairs(DATA,columns=c(1:8),tittle="scmpidd",axisLabels="show")
install.packages("ggplot2")
install.packages("GGally")
library(ggplot2)
library(GGally)
dim(data)
[1] 768   9
head(data)
tail(data)
DPF=data[,7]
DPF
5
x1=data[,1]
x2=data[,2]
x3=data[,3]
x4=data[,4]
x5=data[,5]
x6=data[,6]
x7=data[,8]
model_1=lm(DPF~x1+x2+x3+x4+x5+x6+x7)
summary(model_1)
plot(x5)
model_2<-lm(DPF~x1+x2+x3+x4+x6+x7)
summary(model_2)
cbind(x1,x2,x3,x4,x5,x6,x7))
library(ggcorrplot)
??vif
library(car)
install.packages(car)