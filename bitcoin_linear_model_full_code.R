df = read.csv("btc_weekly_data5.csv")

# removing non relevant predictors
data = df[,-1] #removing date column
data$real_cap_var = data$real.cap.percent
data = data[,-c(5,19,13,14)]

# exploratory analysis
par(mfrow = c(5, 3), mar = c(4, 4, 2, 1))
plot(data$ggt, data$log_btc, ylab = "Btc return", xlab = "ggt")
plot(data$open_int, data$log_btc, ylab = "Btc return", xlab = "open_int")
plot(data$non_comm, data$log_btc, ylab = "Btc return", xlab = "non_comm")
plot(data$fg_value, data$log_btc, ylab = "Btc return", xlab = "fg_value")
plot(data$m2, data$log_btc, ylab = "Btc return", xlab = "m2")
plot(data$fed_asset, data$log_btc, ylab = "Btc return", xlab = "fed_asset")
plot(data$comm, data$log_btc, ylab = "Btc return", xlab = "comm")
plot(data$log_sp500, data$log_btc, ylab = "Btc return", xlab = "log_sp500")
plot(data$log_nifty, data$log_btc, ylab = "Btc return", xlab = "log_nifty")
plot(data$log_eth, data$log_btc, ylab = "Btc return", xlab = "log_eth")
plot(data$mvrv_zscore, data$log_btc, ylab = "Btc return", xlab = "mvrv_zscore")
plot(data$miners_reserve, data$log_btc, ylab = "Btc return", xlab = "minerse_reserve")
plot(data$waves6mm, data$log_btc, ylab = "Btc return", xlab = "waves6mm")
plot(data$waves1to2yy, data$log_btc, ylab = "Btc return", xlab = "waves1to2yy")
plot(data$real_cap_var, data$log_btc, ylab = "Btc return", xlab = "real_cap_var")


cor_matrix = cor(data)
corrplot(cor_matrix, 
         method = "number", 
         type = "upper", 
         order = "hclust", 
         addCoef.col = "black", 
         tl.col = "black", 
         tl.srt = 45,
         number.cex = 0.5)

# defining the weight for the wls
data$fg_weights = abs(data$fg_value - 50)
data$fg_weights[data$fg_weights == 0] = 1


# best subeset selection
model = regsubsets(log_btc ~ . + I(log_nifty^2)  - fg_weights , 
                   data = data, weights = data$fg_weights, nvmax = 100)
summ = summary(model)


## computing akaike values
n = 347
aic_values = numeric(16)

for (k in 1:16) {
  rss = summ$rss[k]  
  aic_values[k] = n * log(rss / n) + 2 * k
}
aic_values

# plotting metrics for variable selection
par(mfrow = c(2, 2))
for (i in 1) {
  plot(summ$bic, type = "b", xlab = "Number of predictors", ylab = "BIC", col = 14)
  abline(v = which.min(summ$bic), col = "blue", lty = 2)
  abline(v = 4, col = "red", lty = 2)
  
  plot(summ$adjr2, type = "b", xlab = "Number of predictors", ylab = "Adjust R^2", col = 14)
  abline(v = which.max(summ$adjr2), col = "blue", lty = 2)
  abline(v = 4, col = "red", lty = 2)
  
  plot(summ$cp, type = "b", xlab = "Number of predictors", ylab = "CP", col = 14)
  abline(v = which.min(summ$cp), col = "blue", lty = 2)
  abline(v = 4, col = "red", lty = 2)
  
  plot(aic_values, type = "b", xlab = "Number of predictors", ylab = "AIC", col = 14)
  abline(v = which.min(aic_values), col = "blue", lty = 2)
  abline(v = 4, col = "red", lty = 2)
}


# best models, alternativly use for loop 

# Model 1 (wls1)
wls1 <- lm(log_btc ~ real_cap_var, data = data, weights = data$fg_weights)

# Model 2 (wls2)
wls2 <- lm(log_btc ~ mvrv_zscore + real_cap_var, data = data, weights = data$fg_weights)

# Model 3 (wls3)
wls3 <- lm(log_btc ~ fg_value + mvrv_zscore + real_cap_var, data = data, weights = data$fg_weights)

# Model 4 (wls4)
wls4 <- lm(log_btc ~ fg_value + fed_asset + mvrv_zscore + real_cap_var, data = data, weights = data$fg_weights)

# Model 5 (wls5)
wls5 <- lm(log_btc ~ fg_value + fed_asset + mvrv_zscore + waves1to2yy + real_cap_var, data = data, weights = data$fg_weights)

# Model 6 (wls6)
wls6 <- lm(log_btc ~ fg_value + fed_asset + log_nifty + mvrv_zscore + waves1to2yy + real_cap_var, data = data, weights = data$fg_weights)

# Model 7 (wls7)
wls7 <- lm(log_btc ~ fg_value + fed_asset + log_sp500 + log_nifty + mvrv_zscore + waves1to2yy + real_cap_var, data = data, weights = data$fg_weights)

# Model 8 (wls8)
wls8 <- lm(log_btc ~ fg_value + fed_asset + log_sp500 + log_nifty + mvrv_zscore + miners_reserve + waves1to2yy + real_cap_var, data = data, weights = data$fg_weights)

# Model 9 (wls9)
wls9 <- lm(log_btc ~ non_comm + fg_value + fed_asset + comm + log_sp500 + log_nifty + mvrv_zscore + waves6mm + real_cap_var, data = data, weights = data$fg_weights)

# Model 10 (wls10)
wls10 <- lm(log_btc ~ non_comm + fg_value + fed_asset + comm + log_sp500 + log_nifty + mvrv_zscore + miners_reserve + waves6mm + real_cap_var, data = data, weights = data$fg_weights)

# Model 11 (wls11)
wls11 <- lm(log_btc ~ open_int + non_comm + fg_value + fed_asset + comm + log_sp500 + log_nifty + mvrv_zscore + miners_reserve + waves6mm + real_cap_var, data = data, weights = data$fg_weights)

# Model 12 (wls12)
wls12 <- lm(log_btc ~ open_int + non_comm + fg_value + m2 + fed_asset + comm + log_sp500 + log_nifty + mvrv_zscore + miners_reserve + waves6mm + real_cap_var, data = data, weights = data$fg_weights)

# Model 13 (wls13)
wls13 <- lm(log_btc ~ open_int + non_comm + fg_value + m2 + fed_asset + comm + log_sp500 + log_nifty + mvrv_zscore + miners_reserve + waves6mm + waves1to2yy + real_cap_var, data = data, weights = data$fg_weights)

# Model 14 (wls14)
wls14 <- lm(log_btc ~ open_int + non_comm + fg_value + m2 + fed_asset + comm + log_sp500 + log_nifty + mvrv_zscore + miners_reserve + waves6mm + waves1to2yy + real_cap_var + I(log_nifty^2), data = data, weights = data$fg_weights)

# Model 15 (wls15)
wls15 <- lm(log_btc ~ open_int + non_comm + fg_value + m2 + fed_asset + comm + log_sp500 + log_nifty + log_eth + mvrv_zscore + miners_reserve + waves6mm + waves1to2yy + real_cap_var + I(log_nifty^2), data = data, weights = data$fg_weights)

# Model 16 (wls16)
wls16 <- lm(log_btc ~ ggt + open_int + non_comm + fg_value + m2 + fed_asset + comm + log_sp500 + log_nifty + log_eth + mvrv_zscore + miners_reserve + waves6mm + waves1to2yy + real_cap_var + I(log_nifty^2), data = data, weights = data$fg_weights)


# shortcut formula for linear models
loocv_mse_shortcut = function(model) {
  hatvalues = hatvalues(model)  # leverage
  residuals = residuals(model)  # residuals
  mse_loocv = mean((residuals / (1 - hatvalues))^2)  # Formula LOOCV
  return(mse_loocv)
  
}

test_mse_loocv = c(loocv_mse_shortcut(wls1), 
                   loocv_mse_shortcut(wls2), 
                   loocv_mse_shortcut(wls3), 
                   loocv_mse_shortcut(wls4), 
                   loocv_mse_shortcut(wls5), 
                   loocv_mse_shortcut(wls6), 
                   loocv_mse_shortcut(wls7), 
                   loocv_mse_shortcut(wls8), 
                   loocv_mse_shortcut(wls9), 
                   loocv_mse_shortcut(wls10), 
                   loocv_mse_shortcut(wls11), 
                   loocv_mse_shortcut(wls12), 
                   loocv_mse_shortcut(wls13), 
                   loocv_mse_shortcut(wls14), 
                   loocv_mse_shortcut(wls15), 
                   loocv_mse_shortcut(wls16)
)
for (iter in 1:1) {
  plot(test_mse_loocv, col = 14,type = "b", pch = 19,
       xlab = "Number of predictors",
       ylab = "CV error")
  abline(v = which.min(test_mse_loocv), col = "blue", lty = 2)
}


model = lm(log_btc ~ . + I(log_nifty^2) - fg_weights, 
           weights = data$fg_weights, data = data)
X = model.matrix(model)[,-1]
p = dim(X)[2] - 1
y = data$log_btc
grid = 10^seq(3, -5, length = 100)


 # lasso regresion for variable selection (alternative method)
par(mfrow = c(1, 2))
lasso.mod = glmnet(x = X, y, alpha = 1, standardize = TRUE, lambda = grid) 
set.seed(1)
cv.out1 = cv.glmnet(X, y, alpha = 1, nfolds = 25)
plot(cv.out1)

bestlam1 = cv.out1$lambda.min
se1lam1 = cv.out1$lambda.1se



lasso.mod = glmnet(X , y ,alpha=1, lambda = grid, standardize = TRUE)
std.coeff = lasso.mod$beta[-1,] * matrix(apply(X,2,sd)[-1],nrow=p,ncol=length(grid),
                                         byrow=FALSE)
for (i in 1) {
  matplot(lasso.mod$lambda,t(std.coeff),type='l',lty=1,lwd=2,col=rainbow(p),
          log='x',xlab='Lambda',ylab='Standaridized Coefficients', xlim=c(1e-03,0.4))
  
  legend('topright', legend = rownames(std.coeff), col=rainbow(p), lty=1, lwd=2, 
         cex=.6)
  
  abline(v = bestlam1, lty=2, col='orange',lwd=3)
  abline(v = se1lam1, lty=3, col='orange',lwd=3)
}


# best model
wls = lm(log_btc ~ fg_value + fed_asset + mvrv_zscore + real_cap_var, 
data = data, weights = data$fg_weights)
summary(wls)

# checking collinearity
vif(wls)


# diagnostics
par(mfrow = c(2, 2))
df$date = as.Date(df$date, format = "%Y-%m-%d")
residuals_wls = residuals(wls)

for (i in 1:1) {
  plot(fitted(wls), residuals(wls),
       xlab = "Fitted values", ylab = "Residuals", 
       pch = 19, cex = 0.8)
  abline(h = 0, col = 2)
}

for (i in 1:1) {
  qqnorm(residuals(wls), pch = 16, col = "orange")
  qqline(residuals(wls), lwd = 2, col = "black")
}

acf(residuals_wls, main="Residuals ACF", lag.max=30)


for (i in 1:1) {
  plot(df$date, residuals_wls,
       type = "l",
       main = "Residuals vs. Time",
       xlab = "Date",
       ylab = "Residuals",
       col = "black")
  
  abline(h = 0, col = 3)
}

shapiro.test(residuals(wls))

datanooout = data[c(1  ,33 , 37, 101, 144, 240, 344),]
wls_noout = lm(log_btc ~ fg_value + fed_asset + mvrv_zscore + real_cap_var,
               data = datanooout, weights = datanooout$fg_weights)
shapiro.test(residuals(wls_noout))

# outliers
rsta = rstandard(wls)
unique(which(rsta < -3 | rsta > 3))
df[c(1  ,33 , 37, 101, 144, 240, 344), 13] # log_btc values of outliers

# high leverage points
infl <- influence(wls)
hat <- infl$hat
hat[which(hat>=(2*5/nrow(data)))]

# influential points
infl <- influence(wls)
hat <- infl$hat
hat[which(hat>=(2*5/nrow(data)))]


summary = summary(wls)
summary$coefficients[,c(1,2)]
confint(wls)
summary$coefficients[,4]


# prediction
(prediction = predict(wls, newdata = data.frame(fg_value = 21, fed_asset = -16231,
                                                mvrv_zscore = 1.85, 
                                                real_cap_var = 0.08),type = "response", interval = "confidence"))

# fake data simulation
set.seed(123456)
n = nrow(data)
X = model.matrix(wls)  
beta = coef(wls)       


y_sim = X %*% beta + rnorm(n, mean = 0, sd = sigma(wls) / sqrt(data$fg_weights))

data_simulated = data.frame(Observed = data$log_btc, Simulated = y_sim)

for (i in 1) {
  plot(data_simulated$Observed, data_simulated$Simulated,
       main = "Observed Values vs. Simulated Values (WLS)",
       xlab = "Observed Values",
       ylab = "Simulated Values",
       pch = 19,
       col = rgb(1, 0.5, 0, 0.5))
  abline(0, 1, col = "black")
}


