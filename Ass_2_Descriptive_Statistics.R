# Load built-in datasets
data(mtcars)
data(cars)
data(iris)

# Explore the mtcars dataset
summary(mtcars)
str(mtcars)
quantile(mtcars$mpg)

# Explore the cars dataset
summary(cars)
class(cars)
dim(cars)
quantile(cars$speed)

# Aggregate and subset operations on iris dataset
aggregate(. ~ Species, data = is, mean)

subset(iris, Sepal.Length == 5.0)
subset(iris, Species == "setosa")
subset(iris, Species == "versicolor" & Petal.Length > 4.5)

aggregate(Sepal.Length ~ Species, data = iris, FUN = sd)
