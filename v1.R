# library
library(corrplot)
library(dplyr)
library(ggplot2)
library(reshape2)
library(RColorBrewer)
# Load data
ford = read.csv("C:/Users/uddee/Documents/ford.csv", header=TRUE)

# Convert categorical variables to factors
ford$model = factor(ford$model)
ford$transmission = factor(ford$transmission)
ford$fuelType = factor(ford$fuelType)

# Quick check
str(ford)
head(ford, n=5)

sum(ford$year > 2025) 
ford = ford[ford$year < 2025 & ford$engineSize >= 1, ]

ford <- subset(ford, fuelType %in% names(which(table(fuelType) > 2)))
ford$fuelType <- droplevels(ford$fuelType)

NROW(ford)

############################################################################
## ______________________________________
# EDA
# univariate 
# Response variable
ggplot(ford, aes(x = price)) +
  geom_histogram(binwidth = 2000, col = "#461138", fill = "#a37a35") +
  labs(title = "Histogram of Price",
       x = "Price",
       y = "Count") +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5))


# To formally determine the optimal power transformation for the target variable 'Price', a Box-Cox test was conducted.
library(MASS)
bc = boxcox(price ~ year + mileage + engineSize, data = ford)
lambda = bc$x[which.max(bc$y)]
print(lambda)

# BOX_COX transformation
ggplot(ford, aes(x = (((price)**(lambda)-1)/lambda))) +
  geom_histogram(col = "#138", fill = "#125") +
  labs(title = "Histogram of BOx-Cox transformation of Price",
       x = "((Price)**(0.1) -1)/0.1",
       y = "Count") +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5))

# QQ plot
ggplot(ford, aes(sample = (((price)**(lambda)-1)/lambda))) +
  stat_qq(color = "darkblue", size = 1.8, alpha = 0.8) +  # use size, not linewidth
  stat_qq_line(col = "darkred", linewidth = 0.512) +
  theme_bw() +
  labs(title = "Q-Q Plot of Box-Cox transformed Price",
       x = "Theoretical Quantiles",
       y = "Sample Quantiles") +
  theme(plot.title = element_text(hjust = 0.5))

# since lambda is close to 0 use log transformation
# log transformation on response
ggplot(ford, aes(x = log(price))) +
  geom_histogram(col = "#138", fill = "#125") +
  labs(title = "Histogram of log of Price",
       x = "Log(Price)",
       y = "Count") +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5))

# QQ plot
ggplot(ford, aes(sample = log(price))) +
  stat_qq(color = "darkblue", size = 1.8, alpha = 0.8) +  # use size, not linewidth
  stat_qq_line(col = "darkred", linewidth = 0.512) +
  theme_bw() +
  labs(title = "Q-Q Plot of log(price)",
       x = "Theoretical Quantiles",
       y = "Sample Quantiles") +
  theme(plot.title = element_text(hjust = 0.5))

# Squareroot trasformation on response
ggplot(ford, aes(x = sqrt(price))) +
  geom_histogram(col = "#fffff8", fill = "#535") +
  labs(title = "Histogram of square root of Price",
       x = "Square root of Price",
       y = "Count") +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5))

# QQ plot
ggplot(ford, aes(sample = sqrt(price))) +
  stat_qq(color = "darkblue", size = 1.8, alpha = 0.8) +  # use size, not linewidth
  stat_qq_line(col = "darkred", linewidth = 0.512) +
  theme_bw() +
  labs(title = "Q-Q Plot of sqrt(price)",
       x = "Theoretical Quantiles",
       y = "Sample Quantiles") +
  theme(plot.title = element_text(hjust = 0.5))


# group by year
library(dplyr)
yearprice = ford %>% 
  group_by(year) %>% 
  summarise(
    mean_price = mean(price, na.rm = TRUE),
    median_price = median(price, na.rm = T),
    n = n(),,
    .groups = "drop")

ggplot(yearprice, aes(x = year, y = mean_price)) +
  geom_line(color = "darkred", lwd = 0.6) +
  geom_point(color = "darkblue") +
  labs(
    title = "Mean Price by Year",
    x = "Year",
    y = "Mean Price"
  ) +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5))

ggplot(yearprice, aes(x = year, y = median_price)) +
  geom_line(color = "darkred", lwd = 0.6) +
  geom_point(color = "darkblue") +
  labs(
    title = "Median Price by  Year",
    x = "Year",
    y = "Median Price"
  ) +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5))


# group by model and year then find the mean price

meanprice = ford %>% 
  group_by(model, year) %>% 
  summarise(
    mean_price = mean(price, na.rm = TRUE),
    n = n(),
    .groups = "drop")

ggplot(meanprice, aes(x = year, y = mean_price, group = model, color = model)) +
  geom_line() +
  geom_point() +
  labs(
    title = "Mean Price by Model and Year",
    x = "Year",
    y = "Mean Price"
  ) +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5))

# quantitative variables
# mileage
ggplot(ford, aes(x = mileage)) +
  geom_histogram(binwidth = 7000, col = "#fffff8", fill = "#532225") +
  labs(title = "Histogram of Mileage",
       x = "Mileage",
       y = "Count") +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5))

# MPG
ggplot(ford, aes(x = mpg)) +
  geom_histogram(binwidth = 10, col = "#fffff8", fill = "#225") +
  labs(title = "Histogram of Mileage",
       x = "Mileage",
       y = "Count") +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5))

# engine size
ggplot(ford, aes(x = engineSize)) +
  geom_histogram(col = "#311", fill = "#f99888") +
  labs(title = "Histogram of Engine Size",
       x = "Engine Size",
       y = "Count") +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5))

# tax
ggplot(ford, aes(x = tax)) +
  geom_histogram(col = "#311", fill = "#888") +
  labs(title = "Histogram of tax",
       x = "Tax",
       y = "Count") +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5))

# by car fuel type
ggplot(ford, aes(x = fuelType, y = tax)) +
  geom_boxplot(fill = "#555f95", width = 0.6) +
  labs(title = "Tax across Fuel type",
       x = "Fuel type",
       y = "Count") +
  coord_flip() +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5))

ggplot(ford, aes(x = tax, fill = fuelType)) +
  geom_density(alpha = 0.8) +
  facet_wrap(~fuelType) +
  scale_fill_viridis_d() +
  theme_classic() +
  theme(legend.position = "none")


# categorical variables
# transmission
ggplot(ford, aes(x = reorder(transmission, transmission, FUN = length, decreasing = T))) +
  geom_bar(fill = "#532225", width = 0.5) +
  labs(title = "Bar chart of Transmission",
       x = "Transmission",
       y = "Count") +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5))

# fuel type
ggplot(ford, aes(x = reorder(fuelType, fuelType, FUN = length, decreasing = T))) +
  geom_bar(fill = "#115665", width = 0.5) +
  labs(title = "Bar chart of Fuel type",
       x = "Fuel Type",
       y = "Count") +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5))

# Bivariate
# price w.r to Fuel Type
# fuel type
ggplot(ford, aes(x = fuelType, y = price)) +
  geom_boxplot(fill = "#115f95", width = 0.5) +
  labs(title = "Price across Fuel type",
       x = "Fuel Type",
       y = "Count") +
  coord_flip() +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5))

# price w.r to transmission 
ggplot(ford, aes(x = transmission, y = price)) +
  geom_boxplot(fill = "#555f95", width = 0.6) +
  labs(title = "Price across Transmission",
       x = "Transmission",
       y = "Count") +
  coord_flip() +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5))

# price vs mileage
ggplot(ford, aes(x = mileage, y = price)) +
  geom_point(color = "#885f65", alpha = 0.7) +
  labs(title = "Mileage vs Price",
       x = "Mileage",
       y = "Price"
  ) +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5))

# price vs mpg
ggplot(ford, aes(x = mpg, y = price)) +
  geom_point(color = "#485f65", alpha = 0.7) +
  labs(title = "MPG vs Price",
       x = "MPG",
       y = "Price"
  ) +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5))

# price vs engine sixe
ggplot(ford, aes(x = engineSize, y = price)) +
  geom_point(color = "#231f65", alpha = 0.7) +
  labs(title = "Engine Size vs Price",
       x = "Engine Size",
       y = "Price"
  ) +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5))

# tax vs price
ggplot(ford, aes(x = tax, y = price)) +
  geom_point(color = "#231f65", alpha = 0.7) +
  labs(title = "Tax vs Price",
       x = "Tax",
       y = "Price"
  ) +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5))





# Select quantitative variables
quant_vars = ford %>%
  select(year, mileage, tax, mpg, engineSize)

# Calculate correlation matrix
cor_matrix = cor(quant_vars, use = "complete.obs")

# Melt the correlation matrix
melted_cor = melt(cor_matrix, varnames = c("Var1", "Var2"), value.name = "Correlation")

# Keep only upper triangle correctly
melted_cor_upper <- melted_cor %>%
  filter(as.numeric(Var1) < as.numeric(Var2))  # Use original numeric positions

# Create heatmap
ggplot(melted_cor_upper, aes(x = Var1, y = Var2, fill = Correlation)) +
  geom_tile(color = "white", size = 0.5) +
  geom_text(aes(label = round(Correlation, 2)), 
            color = "black", 
            size = 4,
            fontface = "bold") +
  scale_fill_gradient2(low = "#D73027", 
                       mid = "#FFFFBF", 
                       high = "#2166AC",
                       midpoint = 0,
                       limits = c(-1, 1),
                       name = "Correlation") +
  scale_x_discrete(position = "top") +
  labs(title = "Multicollinearity Heatmap - Quantitative Variables") +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(size = 16, 
                              face = "bold", 
                              color = "#1B4F72",
                              margin = margin(b = 10)),
    plot.subtitle = element_text(size = 11, 
                                 color = "#5D6D7E",
                                 margin = margin(b = 20)),
    axis.title.x = element_blank(),
    axis.title.y = element_blank(),
    axis.text.x = element_text(angle = 45, 
                               hjust = 0, 
                               vjust = 0.5,
                               size = 11,
                               color = "#2C3E50",
                               face = "bold"),
    axis.text.y = element_text(size = 11,
                               color = "#2C3E50",
                               face = "bold"),
    panel.grid = element_blank(),
    legend.position = "right",
    legend.title = element_text(size = 10, face = "bold"),
    legend.text = element_text(size = 9),
    plot.background = element_rect(fill = "white", color = NA),
    plot.margin = margin(20, 20, 20, 20)
  ) +
  coord_fixed()

#################################################################
# Advance ------

library(forcats)
ford$models <- fct_collapse(ford$model,
                            Other = c(" Fusion"," Streetka"," Ranger","Focus"," Transit Tourneo",
                                      " Escort"))
set.seed(111)
train_idx <- sample(1:nrow(ford), size = 0.7 * nrow(ford), replace = FALSE)

train_data <- ford[train_idx, ]
test_data  <- ford[-train_idx, ]



# original Full Model
mfull = lm(price ~ models + year + transmission + mileage + fuelType + tax + mpg + engineSize,
           data=train_data)

fullsum = summary(mfull)
fullsum

# Overall F test: compare with intercept-only model
mre0 = lm(price ~ 1, data=train_data)
anova(mre0, mfull)

# Confidence intervals for full model coefficients
#confint(mfull, level=0.95)

# Initial diagnostic checking for full model
par(mfrow=c(2,2))
plot(mfull)

# Equal varience
par(mfrow=c(1,1))
plot(mfull$fitted.values, resid(mfull),
     xlab="Fitted Values", ylab="Residuals", col="darkblue")
abline(h=0, col="red")

# Normality
par(mfrow=c(1,1))
qqnorm(resid(mfull), ylab="Residuals", col="darkblue")
qqline(resid(mfull), col="red")
hist(resid(mfull), main="Histogram of Residuals", xlab="Residuals", col="lightblue")

# Outliers / Influence / Leverage for full model
jack = rstudent(mfull)
cook = cooks.distance(mfull)
lev = hatvalues(mfull)

nobs = nrow(ford)
p = length(coef(mfull)) - 1
al = 0.05
outqt = qt(al/(nobs*2), (nobs-p-2))

par(mfrow=c(1,1))
plot(jack, ylab="Studentized Residuals", main="Studentized Residuals", col="darkblue")
abline(h=outqt, col="red")
abline(h=abs(outqt), col="red")

plot(cook, ylab="Cook's Distance", main="Cook's Distance", col="blue")

plot(lev, ylab="Leverage", main="Leverage", col="blue")
abline(h=2*(p+1)/nobs, col="red")

which(abs(jack) > abs(outqt))
which(cook > 4/nobs)
which(lev > 2*(p+1)/nobs)

# Multicollinearity
library(faraway)
vif(mfull)

## Model Selection by AIC
#library(MASS)
#mbest = stepAIC(mfull, direction="both", trace=FALSE)
#summary(mbest)
#
## Model Selection by BIC
#library(leaps)
#outreg<-regsubsets(price~models + year + transmission + mileage + fuelType + tax + mpg + engineSize
#                   ,data=train_data,nbest=10, really.big = TRUE)
#summary(outreg)$which[which.min(summary(outreg)$bic), ]
#
## Model Selection by lasso
#library(glmnet)
#
#x=data.matrix(train_data, rownames.force = NA)[,c(-3,-1)]
##x=data.matrix(ford, rownames.force = NA)[,-3]
#y=data.matrix(train_data, rownames.force = NA)[,3]
#set.seed(2625)
#fit=glmnet::cv.glmnet(x,y, nfolds=5) # Separate the data into nfolds randomly
#coef.glmnet(fit, s = "lambda.1se")   # glmnet uses the centered model
#
#
## Selected models
#mfull1 = lm(price ~ models + year + mileage + fuelType + mpg + engineSize,
#            data=train_data)
#
#fullsum1 = summary(mfull1)
#
#c(fullsum$adj.r.squared,fullsum1$adj.r.squared)
#
## Compare full model and selected model1/2
#AIC(mfull, mfull1)
#BIC(mfull,mfull1)
#
#
#pred_full <- predict(mfull, newdata = test_data[,-3])
#pred_full1 <- predict(mfull1, newdata = test_data[,-3])
#
#sqrt(mean((test_data$price - pred_full)^2))
#sqrt(mean((test_data$price - pred_full1)^2))

################################################################################
#logmodel
# Full Model
train_data$price=log(train_data$price)
mfull = lm(price ~ models + year + transmission + mileage + fuelType + tax + mpg + engineSize,
           data=train_data)

fullsum = summary(mfull)
fullsum


# Overall F test: compare with intercept-only model
mre0 = lm(price ~ 1, data=train_data)
anova(mre0, mfull)

# Confidence intervals for full model coefficients
#confint(mfull, level=0.95)

# Goodness of fit

# Residual plots
par(mfrow=c(1,1))
plot(mfull$fitted.values, resid(mfull),
     xlab="Fitted Values", ylab="Residuals", col="black")
abline(h=0, col="orange")

# Normality
par(mfrow=c(1,1))
qqnorm(resid(mfull), ylab="Residuals", col="black")
qqline(resid(mfull), col="orange")
hist(resid(mfull), main="Histogram of Residuals", xlab="Residuals", col="lightblue")

# Outliers / Influence / Leverage for full model
jack = rstudent(mfull)
cook = cooks.distance(mfull)
lev = hatvalues(mfull)

nobs = nrow(ford)
p = length(coef(mfull)) - 1
al = 0.05
outqt = qt(al/(nobs*2), (nobs-p-2))

par(mfrow=c(1,1))
plot(jack, ylab="Studentized Residuals", main="Studentized Residuals", col="black")
abline(h=outqt, col="orange")
abline(h=abs(outqt), col="orange")

plot(cook, ylab="Cook's Distance", main="Cook's Distance", col="blue")

plot(lev, ylab="Leverage", main="Leverage", col="blue")
abline(h=2*(p+1)/nobs, col="red")

which(abs(jack) > abs(outqt))
which(cook > 4/nobs)
which(lev > 2*(p+1)/nobs)

# Multicollinearity
library(faraway)
vif(mfull)

# Model Selection by AIC
library(MASS)
mbest = stepAIC(mfull, direction="both", trace=FALSE)
summary(mbest)

# Model Selection by BIC
library(leaps)
outreg<-regsubsets(price~models + year + transmission + mileage + fuelType + tax + mpg + engineSize
                   ,data=train_data,nbest=10, really.big = TRUE)
summary(outreg)$which[which.min(summary(outreg)$bic), ]

# Model Selection by lasso
library(glmnet)

x=data.matrix(train_data, rownames.force = NA)[,c(-3,-1)]
#x=data.matrix(ford, rownames.force = NA)[,-3]
y=data.matrix(train_data, rownames.force = NA)[,3]
set.seed(2625)
fit=glmnet::cv.glmnet(x,y, nfolds=5) # Separate the data into nfolds randomly
coef.glmnet(fit, s = "lambda.1se")   # glmnet uses the centered model


# Selected models
mfull1 = lm(price ~ models + year + mileage + fuelType + mpg + engineSize,
            data=train_data)

fullsum1 = summary(mfull1)

c(fullsum$adj.r.squared,fullsum1$adj.r.squared)

# Compare full model and selected model1/2
AIC(mfull, mfull1)
BIC(mfull,mfull1)


pred_full <- predict(mfull, newdata = subset(test_data, select = -price))
pred_full1 <- predict(mfull1, newdata = test_data[,-3])

sqrt(mean((test_data$price - (exp(pred_full)))^2))
sqrt(mean((test_data$price - (exp(pred_full1)))^2))

################################################################################
# VIF for final model
vif(mfull1)
