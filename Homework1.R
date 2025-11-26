install.packages("ISLR2")
library(ISLR2)
data("Auto")
auto_data <- Auto

# questa parte non ripeterla che l'hai già fatta

model <- lm(mpg ~ horsepower, data = Auto)   # response variable ~ predictor_ variable 

summary(model)
plot(model)

#fine punto 1

# punto 2

  model1 <- lm(mpg ~ horsepower, data = Auto)                 
  model2 <- lm(mpg ~ horsepower + I(horsepower^2) , data = Auto)  
  model3 <- lm(mpg ~ horsepower + I(horsepower^2) + I(horsepower^3), data = Auto)  
  model4 <- lm(mpg ~ horsepower + I(horsepower^2) + I(horsepower^3) + I(horsepower^4), data = Auto)  

plot(Auto$horsepower, Auto$mpg, 
     main = "Polynomial models",
     xlab = "Horsepower", 
     ylab = "MPG",
     pch = 19, col = "grey")  #grafico di dispersione dei dati


horsepower_values <- seq(min(Auto$horsepower), max(Auto$horsepower), length.out = 100)

lines(horsepower_values, predict(model1, newdata = data.frame(horsepower = horsepower_values)), col = "blue", lwd = 2)
lines(horsepower_values, predict(model2, newdata = data.frame(horsepower = horsepower_values)), col = "red", lwd = 2)
lines(horsepower_values, predict(model3, newdata = data.frame(horsepower = horsepower_values)), col = "green", lwd = 2)
lines(horsepower_values, predict(model4, newdata = data.frame(horsepower = horsepower_values)), col = "purple", lwd = 2)

legend("topright", legend = c("Grado 1", "Grado 2", "Grado 3", "Grado 4"),
       col = c("blue", "red", "green", "purple"), lty = 1, lwd = 2)

#fine punto 2

# Punto 3

r2_model1 <- summary(model1)$r.squared
r2_model2 <- summary(model2)$r.squared
r2_model3 <- summary(model3)$r.squared
r2_model4 <- summary(model4)$r.squared

cat("R² of the model of degree 1:", r2_model1, "\n")
cat("R² of the model of degree 2:", r2_model2, "\n")
cat("R² of the model of degree 3:", r2_model3, "\n")
cat("R² of the model of degree 4:", r2_model4, "\n")

# fine punto 3 

# Punto 4

anova(model1, model2, model3, model4)
