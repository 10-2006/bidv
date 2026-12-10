exp 5

data(iris)

# Keep two classes only (Logistic Regression is binary)
df <- subset(iris, Species != "setosa")
df$Species <- factor(df$Species)

# 70% training / 30% test split
set.seed(123)
index <- sample(1:nrow(df), 0.70 * nrow(df))
train <- df[index, ]
test  <- df[-index, ]

# Train the model on the training set only
model <- glm(Species ~ Sepal.Length + Sepal.Width +
               Petal.Length + Petal.Width,
             data = train, family = binomial)

# Predict on the test set and convert to class labels
prob <- predict(model, newdata = test, type = "response")
pred <- ifelse(prob >= 0.5, "virginica", "versicolor")
pred <- factor(pred, levels = levels(test$Species))

# Confusion matrix and test accuracy
cm <- table(Actual = test$Species, Predicted = pred)
print(cm)

accuracy <- sum(diag(cm)) / sum(cm)
cat("Accuracy:", accuracy, "\n")

# Visualise the confusion matrix
fourfoldplot(cm, color = c("#B0B0B0", "#404040"),
             main = "Confusion Matrix (Test Set)")




exp 6


library(rpart)
library(rpart.plot)

data(iris)

# Train / test split (70 / 30)
set.seed(123)
index <- sample(1:nrow(iris), 0.70 * nrow(iris))
train <- iris[index, ]
test  <- iris[-index, ]

# Build the decision tree
tree_model <- rpart(
  Species ~ Sepal.Length + Sepal.Width +
    Petal.Length + Petal.Width,
  data = train, method = "class")

print(tree_model)
rpart.plot(tree_model)          # visualise the tree

# Predict on the test set
pred <- predict(tree_model, newdata = test, type = "class")

# Confusion matrix and accuracy
cm <- table(Actual = test$Species, Predicted = pred)
print(cm)

accuracy <- sum(diag(cm)) / sum(cm)
cat("Accuracy:", accuracy, "\n")


exp 7


data(iris)
x <- iris[, 3:4]          # Petal.Length, Petal.Width

set.seed(123)
km <- kmeans(x, centers = 3, nstart = 20)

km$size                   # number of points in each cluster
km$centers                # final cluster centroids
table(iris$Species, km$cluster)   # clusters vs actual species

# Visualise the clusters and centroids
plot(x, col = km$cluster, pch = 19,
     xlab = "Petal.Length", ylab = "Petal.Width")
points(km$centers, col = 1:3, pch = 8, cex = 2)



exp 8


data(cars)

# Fit the simple linear regression model
model <- lm(dist ~ speed, data = cars)
summary(model)

# Predict stopping distance for new speeds
newdata <- data.frame(speed = c(10, 15, 20))
predictions <- predict(model, newdata)
predictions

# Plot the data and the fitted regression line
plot(cars$speed, cars$dist, pch = 19,
     xlab = "speed", ylab = "dist")
abline(model, col = "red", lwd = 2)

# Mark the predicted values as diamonds
points(newdata$speed, predictions,
       pch = 18, col = "blue", cex = 2)
