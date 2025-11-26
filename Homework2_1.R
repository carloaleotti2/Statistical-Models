# punto 1

url <- "https://users.stat.ufl.edu/~aa/glm/data/Houses.dat"
houses <- read.table(url, header=TRUE)  # header = TRUE specifica che la prima riga contiene i nomi delle colonne
str(houses)
head(houses)
summary(houses)
hist(houses$price, main = "Distribution of House Prices", xlab = "Price (in $1000)", col = "lightblue", breaks = 20)
boxplot(houses$taxes, main = "Boxplot of Taxes", ylab = "Taxes", col = "lightgreen")
plot(houses$size, houses$price, main = "Size vs. Price", xlab = "Size (sq. ft.)", ylab = "Price (in $1000)", pch = 19, col = "blue")
barplot(table(houses$new), main = "Distribution of New vs Used Houses", xlab = "House Type", ylab = "Number of Houses", col = c("lightblue", "lightcoral"))


# punto 2

houses$new <- as.factor(houses$new) # ensures that "new" is a factor variable since it's a binary categorical variable

model_main <- lm(price ~ 1, data = houses)

model_selected <- lm(price ~ (taxes + size + beds + baths + new)^2, data = houses)

fwd.step<-step(object=model_main,direction="forward",scope=formula(model_selected))

# the solution is price ~ taxes + size + new + size:new + taxes:new + taxes:size

bwd.step<-step(object=model_selected,direction="backward",scope=formula(model_main))

# price ~ taxes + size + beds + baths + new + taxes:size + taxes:beds + taxes:baths + taxes:new + size:beds + size:baths + size:new

fwd.bic<-step(object=model_main,direction="forward",scope=formula(model_selected),k=log(nrow(houses)))

# price ~ taxes + size + new + size:new + taxes:new + taxes:size

bwd.bic<-step(object=model_selected,direction="backward",scope=formula(model_main),k=log(nrow(houses)))

# price ~ taxes + size + baths + new + taxes:size + taxes:baths + taxes:new + size:baths + size:new

# io sceglierei il modello bwd.bic

## PUNTO 3 

# in questa verifica i Residuals dovrebbero essere intorno a zero randomicamente, non mostrando alcun pattern chiaro

plot(bwd.bic, which = 1)  # questo sembra meglio ad occhio
plot(bwd.step, which = 1) # sono un pochino più sparsi questi e sono meno vicini a zero
plot(fwd.bic, which = 1)
plot(fwd.step, which = 1)  # questi due sembrano un po' meglio 

# in questa verifica i punti dovrebbero seguire la linea dritta (vede se i residuals sono normalmente distribuiti)

plot(bwd.bic, which = 2)    
plot(bwd.step, which = 2)
plot(fwd.bic, which = 2)
plot(fwd.step, which = 2) # in ogni caso è verificato

# in questa verifica i residuals dovrebbero essere distribuiti in maniera pari tra i valori dei fitted values
# serve per verificare la eteroschedasticità

plot(bwd.bic, which = 3)
plot(bwd.step, which = 3)
plot(fwd.bic, which = 3)
plot(fwd.step, which = 3)  # tutti vanno abbastanza bene

# in questa verifica vediamo se ci sono punti con alto leverage e residuals alto 

plot(bwd.bic, which = 5)
plot(bwd.step, which = 5)
plot(fwd.bic, which = 5)
plot(fwd.step, which = 5)

# in generale osservo che, oltre che fwd.bic e fwd.step sono identici, hanno un diagnostic check migliore

# uso la cook's distance per vedere se ci sono influential data points 

cooks.distance(model_selected) # c'è solo il punto 9 che è oltre 1


## PUNTO 4

model_identity1 <- glm(price ~ 1, family = Gamma(link = "identity"), data = houses)
model_identity2 <- glm(price ~ (taxes + size + beds + baths + new)^2, family = Gamma(link = "identity"), data = houses)

bwd.step1<-step(object=model_identity2,direction="backward",scope=formula(model_identity1))
summary(bwd.step1)

model_log1 <- glm(price ~ 1, family = Gamma(link = "log"), data = houses)
model_log2 <- glm(price ~ (taxes + size + beds + baths + new)^2, family = Gamma(link = "log"), data = houses)

bwd.step2<-step(object=model_log2,direction="backward",scope=formula(model_log1))

summary(bwd.step2)
# devo fare la stessa cosa che ho fatto prima, quindi rimane da finire il punto 4 e fare il punto 5

## PUNTO 5

AIC(fwd.step, bwd.step, fwd.bic, bwd.bic)
