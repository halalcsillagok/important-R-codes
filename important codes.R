#Canva:
#email: 439boldogasszony@gmail.com
#kod: 439canva!

#Adattisztítás

rm(list = ls())

library(readxl)
df <- read_excel("C:/Users/Laci/Corvinus/5. félév/causal data analysis/project/df.xlsx")
View(df)
df <- na.omit(df)
df <- df[!df$polintr %in% c(7, 8, 9),]
df$gndr[df$gndr == 1] <- 0
df$gndr[df$gndr == 2] <- 1
df$high_educ <- ifelse(df$eisced >5, 1, 0)
orszagok <- c("BE","BG","CH","CZ","EE","FI","FR","GB","HR","HU","IE",
              "IS","IT","LT","ME","MK","NL","NO","PT","SI","SK")
szamok <- 1:21
df$country_n <- szamok[match(df$cntry, orszagok)]
write.xlsx(df, file = "adatok.xlsx")
df <- df %>% 
  filter(acc_type == "Hotel",
         !is.na(ratingta)
  )

###################
#                 #
#                 #
#      ÖKo I      #
#                 #
###################

reg0 <- feols(lnprice ~ rating, 
              data = vienna, vcov = "hetero")
datasummary(data = vienna,
            price + lnprice + distance ~ Mean + SD + Min + Max + Median + P01 + P05 + P95 + P99 + N
)
etable(reg0, reg1, reg2, reg3, view = TRUE)
# How to create z-score
# From averages it is simple
df <- df %>% 
  mutate(z_score1 = ( lean1 - mean(lean1, na.rm = T) ) / 
           sd(lean1, na.rm = T)
  )
### standardize all variables with the function "scale"
sd_narm <- function(x){return(sd(x, na.rm = TRUE))}
mean_narm <- function(x){return(mean(x, na.rm = TRUE))}


# PCA - principal component analysis
pca <- df %>% 
  select(matches(c('lean','perf','talent'))) %>%
  select(where(is.numeric)) %>%
  drop_na() %>% 
  ## prcomp() function
  prcomp(., scale. = TRUE)
# Check the eigenvalues and the explained (cummulative) percentages
scr_df <- pca %>%
  broom::tidy(matrix = 'eigenvalues')
##eigenvectors are indeed orthogonal
W = pca$rotation
t(W) %*% W %>% round(., 2)
#Saturated Linear Probability Models
# Linear probability models of good health at endline and smoking
# TOGETHER
lpm1 <- feols(data = share,
              stayshealthy ~ smoking,
              vcov = "hetero")
share <- share %>% 
  mutate(pred1 = predict(lpm1))
# We are interested in the top 1% and bottom 1% characteristics!
#   Is there any meaningful difference?
# Create bins which categorize the predicted values between 1-100, TOGETHER
share <- share %>% 
  mutate(q100_pred_lpm = ntile(pred_lpm, 100))
# Make a summary statistics, using sum_stat for the bottom (q100_pred_lpm==1) 
#   and top 1% (q100_pred_lpm==100), using stats = c('mean','median','sd')
#   and variables c('smoking','ever_smoked','female','age','eduyears','income10','bmi','exerc')
#   use the num_obs = F input for sum_stat
# Top 1%
share %>% 
  filter(q100_pred_lpm==100) %>% 
  datasummary(data = ., smoking+ever_smoked+female+age+eduyears+income10+bmi+exerc ~
                mean + median + sd) 
# Bottom 1%
share %>% 
  filter(q100_pred_lpm==1) %>% 
  datasummary(data = ., smoking+ever_smoked+female+age+eduyears+income10+bmi+exerc ~
                mean + median + sd) 


#LOGIT AND PROBIT MODELS
# To have pretty outcomes, we need to create spline variables
aux_1 <- lspline(share$eduyears, c(8,18))
aux_2 <- lspline(share$bmi, c(35))
share <- share %>% add_column(eduyears_l8   = aux_1[, 1],
                              eduyears_8n18 = aux_1[, 2],
                              eduyears_m18  = aux_1[, 3],
                              bmi_l35       = aux_2[, 1],
                              bmi_m35       = aux_2[, 2]
)
rm(aux_1,aux_2)
model_formula <- formula("stayshealthy ~ smoking + ever_smoked + female + age + 
                          eduyears_l8 + eduyears_8n18 + eduyears_m18 + income10 +
                          bmi_l35 + bmi_m35 + exerc + country")
# lpm (repeating the previous regression)
lpm <- feols(data = share,
             model_formula, vcov = "hetero"
)
etable(lpm, drop='country', digits='r3', digits.stats = 'r3', view = TRUE)
# Save predictions
share$pred_lpm <- predict(lpm)


##LOGIT
# logit coefficients:
logit_model <- feglm(model_formula, 
                     data = share, 
                     family = binomial(link = 'logit'),
                     vcov = 'hetero' )
#coefficient
etable(logit_model, drop='country', digits='r3', digits.stats = 'r3', view = TRUE)
# Calculate the Average Marginal DIFFERENCES via `avg_slopes`
logit_marg <- avg_slopes(logit_model)


##PROBIT
# Probit coefficients: replicate logit, but now use 'probit'
probit_model <- feglm(model_formula, data=share, 
                      family = binomial(link = 'probit'),
                      vcov = 'hetero')
etable(probit_model,drop=c('country'))
# probit marginal differences
probit_marg <- avg_slopes( probit_model)


###################
#                 #
#                 #
#     Idősoros   #
#                 #
###################


#converting to date

PS4$Date <- as.Date(PS4$Date)

#creating quarterly data
PS4$t <- 1:20
PS4$Quater <- quarters(PS4$Date)
PS4$Quater <- as.factor(PS4$Quater)
PS4$Quater <- relevel(PS4$Quater, ref="Q4")

#basic regression
PS4_Modell <- lm(Google_PS4 ~ t + Quater, data = PS4)

#getting the predicted values
PS4$Y_kalap <- PS4_Modell$fitted.values
PS4$residuals <- PS4_Modell$residuals
ggplot(PS4, aes(x=Date)) +
  geom_line(aes(y = Google_PS4, color = "Valós Y_t"), size=1) +
  geom_line(aes(y = Y_kalap, color = "Becsült Y_t"), size=1)

#checking for autocorrelation
PS4$residual_Lag1 <- c(NA, PS4$residuals[1:(length(PS4$residuals)-1)])  #We create a new vector object with the c() function, where the first element is empty, i.e., NA (since there’s no previous value at t=1), and then we append the error term values from 1 to the length of the data minus 1.
PS4$residual_Lag2 <- c(NA, NA, PS4$residuals[1:(length(PS4$residuals)-2)])
cor(PS4[3:nrow(PS4),c("residuals", "residual_Lag1", "residual_Lag2")])

#partial autocorrelation
install.packages("ppcor")
library(ppcor)
pcor(PS4[3:nrow(PS4),c("residuals", "residual_Lag1", "residual_Lag2")])

#no seasonality
GazAr$t <- 1:nrow(GazAr)
TrendGazAr <- lm(GazAr ~ t, data = GazAr)

#exponential trends
ExpTrendGazAr <- lm(log(GazAr) ~ t, data = GazAr)

#ut from exponential
GazAr$ExpTrend <- exp(ExpTrendGazAr$fitted.values)
GazAr$ResidExp <- exp(ExpTrendGazAr$residuals)
GazAr$ResidExpAlternativ <- GazAr$GazAr/GazAr$ExpTrend

#residual standard deviation
s_e_Lin <- sqrt(sum((GazAr$GazAr-GazAr$Trend)^2)/nrow(GazAr))
s_e_Exp <- sqrt(sum((GazAr$GazAr-GazAr$ExpTrend)^2)/nrow(GazAr))

#logarithmic-multiplicative
HDTV_ExpModell <- lm(log(HDTV_Google) ~ t + Month, data = HDTV_Google)

# Saving the Estimated Time Series Values and Residuals to the Data Frame
HDTV_Google$ExpPredictedHDTV <- exp(HDTV_ExpModell$fitted.values)
HDTV_Google$ExpResiduals <- exp(HDTV_ExpModell$residuals)

# Plotting on a Line Chart
ggplot(HDTV_Google, aes(x=Date)) +
  geom_line(aes(y=HDTV_Google, color="True Y_t"), size=1) + 
  geom_line(aes(y=ExpPredictedHDTV, color="Predicted Y_t"), size=1)

#centered moving average
library(forecast)
ma(SmartTV$SmartTV_Google, order = 7)
SmartTV$MA7 <- as.numeric(ma(SmartTV$SmartTV_Google, order = 7))

#calculating the season effect with ma
SmartTV$TrendFiltered <- SmartTV$SmartTV_Google / SmartTV$MA12
SmartTV$Month <- months(SmartTV$Date)
SeasonEffect <- aggregate(TrendFiltered ~ Month, data = SmartTV, FUN = mean)
mean(SeasonEffect$CorrSeasonIndex)

#creation of seasonally adjusted time series
SmartTV$SeasAdjust <- SmartTV$SmartTV_Google / SmartTV$CorrSeasonIndex
SmartTV$t <- 1:nrow(SmartTV)
LinTrend <- lm(SeasAdjust ~ t, data = SmartTV)
SmartTV$Trend <- LinTrend$fitted.values
SmartTV$ModelledTS <- SmartTV$Trend * SmartTV$CorrSeasonIndex

#decompose
SmartTV_ts <- ts(SmartTV$SmartTV_Google, start = c(2011,1), frequency = 12)
DecompMult <- decompose(SmartTV_ts, type = "multiplicative")
plot(DecompMult)
DecompMult$trend

SmartTV$SeasAdjust <- SmartTV$SmartTV_Google / as.numeric(DecompMult$seasonal)
SmartTV$t <- 1:nrow(SmartTV) # you still need to enter the t dates for the linear trend

LinTrend <- lm(SeasAdjust ~ t, data = SmartTV)

# estimated trend value * corrected seasonal index
SmartTV$Modelled <- LinTrend$fitted.values * as.numeric(DecompMult$seasonal)

library(ggplot2)
ggplot(SmartTV, aes(x=Date)) +
  geom_line(aes(y=SmartTV_Google, color = "Original time series"), size = 1) +
  geom_line(aes(y=Modelled, color = "Modelled time series"), size = 1)

#prediction from decomposition model
install.packages("lubridate")
library(lubridate) # As usual, ignore the possible Warnings! :)
ForecastDates <- SmartTV$Date[nrow(SmartTV)] %m+% months(c(1:12))
Forecast <- data.frame(Date = ForecastDates,
                       SmartTV_Google = rep(NA,12),
                       SeasAdjust = rep(NA,12),
                       t = nrow(SmartTV) + 1:12,
                       Modelled = rep(NA,12))
Forecast$Modelled <- predict(LinTrend, newdata = Forecast)
Forecast$Modelled <- Forecast$Modelled * as.numeric(DecompMult$seasonal[1:12])
PredictedSmartTV <- rbind(SmartTV, Forecast)

ggplot(PredictedSmartTV, aes(x=Date)) +
  geom_line(aes(y=SmartTV_Google, color = "Original time series"), size = 1) +
  geom_line(aes(y=Modelled, color = "Modelled time series"), size = 1)

#contrast coding
ContrastMatrix <- contr.sum(7)
contrasts(FB_Filtered$DayofWeek) <- ContrastMatrix
Model_Season_Contrast <- lm(FacebookMobility ~ t + I(t^2) + DayofWeek, data = FB_Filtered)

#white noise simulation uniform distribution
set.seed(1992) # the command locks the simulation's random number generator to always generate the same numbers
WhitenoiseTable <- data.frame(Date = 1:1000,
                              Y_t = runif(1000, -20, 60))
str(WhitenoiseTable)

#white noise simulation normal distribution 
set.seed(1992) # command locks the simulation's random number generator so that the same numbers are always generated
WhitenoiseTable$X_t <- rnorm(1000, 80, 20)

#acf+pacf
acf(WhitenoiseTable$Y_t)
pacf(WhitenoiseTable$Y_t)

#tests 
Box.test(WhitenoiseTable$X_t, lag = 30, type="Ljung-Box")
library(lmtest)
bgtest(WhitenoiseTable$X_t ~ 1, order = 30) # "~ 1" indicates no external dependent variable and "order = 30" controls for p as the maximum lag
dwtest(WhitenoiseTable$X_t ~ 1)

#arma coefficients
my_arma_model <- arima(AR_MA$ARMA_v4, order = c(3,0,2))
my_arma_model
library(lmtest)
coeftest(my_arma_model) # it shows the coefficients and the corresponding p-values
my_arma_model <- arima(AR_MA$ARMA_v4, order = c(2,0,2))
my_arma_model
coeftest(my_arma_model)

#white noise chech for residuals
resid <- my_arma_model$residuals
acf(resid)
pacf(resid)
bgtest(resid ~ 1, order = 23)

install.packages("aTSA")
library(aTSA)
adf.test(Simulations$RWD_t)

#checking differentiated time series stationarity
Simulations$diff_RWD_t <- c(NA,diff(Simulations$RWD_t))
adf.test(Simulations$diff_RWD_t)
ggplot(Simulations, aes(x=t)) +
  geom_line(aes(y=RWD_t, color="RWD"), size = 1) +
  geom_line(aes(y=diff_RWD_t, color="diff_RWD"), size = 1)

GasPrice$DayOfMonday <- as.Date(paste(GasPrice$Year, GasPrice$Week, 1, sep="-"), "%Y-%U-%u")
ggplot(GasPrice, aes(x=DayOfMonday, y=Oct95HUF)) + geom_line(size = 1)

#first order integrated differentiation
GasPrice$d_Oct95HUF <- c(NA, diff(GasPrice$Oct95HUF))
adf.test(GasPrice$d_Oct95HUF)
acf(GasPrice$d_Oct95HUF[-1])
pacf(GasPrice$d_Oct95HUF[-1])
arma_2_3 <- arima(GasPrice$d_Oct95HUF, order = c(2,0,3))
arma_2_3
library(lmtest)
coeftest(arma_2_3)
arma_1_3 <- arima(GasPrice$d_Oct95HUF, order = c(1,0,3))
coeftest(arma_1_3)
ma_3 <- arima(GasPrice$d_Oct95HUF, order = c(0,0,3))
coeftest(ma_3)
bgtest(ma_3$residuals ~ 1, order = 26)
arima_0_1_3 <- arima(GasPrice$Oct95HUF, order = c(0,1,3))
coeftest(arima_0_1_3)

#full box-jenkins analysis
BJ$Quater <- as.factor(BJ$Quater)
library(aTSA)
adf.test(BJ$Y)  #testing whether the ts is stationary
library(ggplot2)
ggplot(BJ, aes(x=t, y=Y)) + geom_line()
BJ$d_Y <- c(NA,diff(BJ$Y))  #removing the trend with differencing
ggplot(BJ, aes(x=t, y=d_Y)) + geom_line()
season_reg <- lm(d_Y ~ Quater, data = BJ[2:nrow(BJ),])     #removing seasonality 
d_Y_seas_corr <- season_reg$residuals
BJ$d_Y_seas_corr <- c(NA,d_Y_seas_corr) 
ggplot(BJ, aes(x=t, y=d_Y_seas_corr)) + geom_line()
adf.test(BJ$d_Y_seas_corr)       #stationarity test for the new model
acf(d_Y_seas_corr)          #examine the correlogram of the stationarity time series
pacf(d_Y_seas_corr)

arma_modell <- arima(d_Y_seas_corr, order = c(2,0,1))      #finding the best model
library(lmtest)
coeftest(arma_modell)
ar2_modell <- arima(d_Y_seas_corr, order = c(2,0,0))
coeftest(ar2_modell)

bgtest(ar2_modell$residuals ~ 1)          #checking if the residuals are white noise
hist(ar2_modell$residuals)
shapiro.test(ar2_modell$residuals)

#xreg
install.packages("fastDummies")
library(fastDummies)
BJ <- dummy_cols(BJ, select_columns = "Quater")
seasonality_variables <- BJ[2:nrow(BJ),c("Quater_Q2", "Quater_Q3", "Quater_Q4")]
d_Y <- diff(BJ$Y)
full_model <- arima(d_Y, order = c(2,0,0), xreg = seasonality_variables)
coeftest(full_model)
predicted_d_Y <- d_Y - full_model$residuals
BJ$Predicted_Y <- diffinv(predicted_d_Y) + BJ$Y[1]
ggplot(BJ, aes(x=t)) +
  geom_line(aes(y=Y, color="True Y"), size=1) +
  geom_line(aes(y=Predicted_Y, color="Predicted Y"), size=1)


#prediction 
prediction_v1 <- predict(ar2_modell, n.ahead = 50)
plot(prediction_v1$pred)

#prediction with dummies  !!!
seasonality_variables[1:5,]
seasonality_prediction <- seasonality_variables[4:13,]
prediction_v2 <- predict(full_model, n.ahead = 10, newxreg = seasonality_prediction)
BJ$Predicted_Y <- as.numeric(BJ$Predicted_Y)
BJ[(nrow(BJ)+1):(nrow(BJ)+10),] <- NA
BJ$d_Y_predicted <- c(NA, d_Y, prediction_v2$pred)
# let's also make up for the missing dates
BJ$t[401:410] <- 401:410
BJ$Y_predicted <- diffinv(BJ$d_Y_predicted[2:410]) + BJ$Y[1]
ggplot(BJ, aes(x=t)) +
  geom_line(aes(y=Y_predicted, color="Predicted Y"), size=1) +
  geom_line(aes(y=Y, color="True Y"), size=1)

#importing MOL stuff and data cleaning
install.packages("forecast")
library(forecast)
install.packages("quantmod")
library(quantmod)
MOL_df <- MOL_df[MOL_df$time != "2017-10-05",]

#finding the best model and forecast
library(forecast)
MOL_df$d_MOL <- c(NA, diff(MOL_df$MOLZar))
adf.test(MOL_df$d_MOL)
my_arima <- arima(MOL_df$MOLZar, order = c(5,1,1))
acf()
pacf()
bg
pred_MOL <- forecast(my_arima, h=100)
plot(pred_MOL)
accuracy(pred_MOL)

#moving averages
install.packages("zoo")
library(zoo) 
GerGDP$MA12 <- rollmean(GerGDP$gdp_per_capita, k=12, fill = NA)
str(GerGDP)

install.packages("pracma")
library(pracma) 
GerGDP$Expon <- movavg(GerGDP$gdp_per_capita, n=9, type='e')

#HP filter
install.packages("mFilter")
library(mFilter)
HP_GerGDP <- hpfilter(GerGDP$gdp_per_capita, freq = 100, type = "lambda")
str(HP_GerGDP)
GerGDP$HP <- HP_GerGDP$trend[,1] # Note that the `trend` element in the list is a one-column data frame, so we need to extract the first column in order to properly insert it into the original `data frame`.

#cycle from HP
GerGDP$HP_Cycle <- HP_GerGDP$cycle
ggplot(GerGDP, aes(x=year)) +
  geom_line(aes(y=HP_Cycle), size=1)

#persistence
acf(Finland$Cik_GDP, lag.max = 1, plot = FALSE)
acf(Finland$Cik_I, lag.max = 1, plot = FALSE)

#co-movement
cor(Finland[,8:10]) # The cycle components are in the last three columns (8-10) of the data frame.

#lead-lag
ccf(Finland$Cik_GDP, Finland$Cik_I, lag.max = 6, plot = FALSE)

#magnitude of fluctuations
install.packages("psych")
library(psych)
describe(Finland[,8:10]) # The cycle components are in the last three columns (8-10) of the data frame.

drop(Forecast)
ForecastDates <- bitcoin_clean$date[nrow(bitcoin_clean)] %m+% months(c(1:4))
Forecast <- data.frame(date = ForecastDates,
                       price = rep(NA,4),
                       SeasAdjust = rep(NA,4),
                       t = nrow(bitcoin_clean) + 1:4,
                       Modelled = rep(NA,4))

Forecast$ModelledTS <- predict(LinTrend, newdata = Forecast)

Forecast$ModelledTS <- Forecast$ModelledTS * as.numeric(Decomp$seasonal[1:4])

missing_cols <- setdiff(colnames(bitcoin_clean), colnames(Forecast))
Forecast[missing_cols] <- NA
colnames(bitcoin_clean)
colnames(Forecast)
Forecast <- Forecast[, colnames(bitcoin_clean)]

Predicted_df <- rbind(bitcoin_clean, Forecast)

#as date
GKI_Fidesz$date <- as.Date(GKI_Fidesz$date)
library(ggplot2)
ggplot(GKI_Fidesz, aes(x=date)) +
  geom_line(aes(y=Fidesz, color="Fidesz"), size=1) +
  geom_line(aes(y=Business, color="Business"), size=1) +
  geom_line(aes(y=Consumer, color="Consumer"), size=1)

#differentiate if not stationary and adf test
GKI_Fidesz$d_Fidesz <- c(NA, diff(GKI_Fidesz$Fidesz))
GKI_Fidesz$d_Business <- c(NA, diff(GKI_Fidesz$Business))
GKI_Fidesz$d_Consumer <- c(NA, diff(GKI_Fidesz$Consumer))
library(aTSA)
adf.test(GKI_Fidesz$d_Fidesz)

#choosing k lag
library(vars)
VARselect(GKI_Fidesz[2:nrow(GKI_Fidesz), c("d_Fidesz", "d_Business", "d_Consumer")], lag.max = 24)

#estimating the coefficients
var_modell <- VAR(GKI_Fidesz[2:nrow(GKI_Fidesz),
                             c("d_Fidesz", "d_Business", "d_Consumer")],
                  p = 2,
                  type = "const")
summary(var_modell)

#wald test
install.packages("aod")
library(aod)
wald.test(b=coef(var_modell$varresult$d_Fidesz),
          Sigma=vcov(var_modell$varresult$d_Fidesz), Terms=c(3,6))
coef(var_modell$varresult$d_Fidesz)
wald.test(b=coef(var_modell$varresult$d_Fidesz),
          Sigma=vcov(var_modell$varresult$d_Fidesz), Terms=c(2,5))
coef(var_modell$varresult$d_Consumer) # To find out where the d_Fidesz lags are located in the equation for the d_Consumer variable in the VAR model, you can simply check the coefficients and identify which positions correspond to the lags of d_Fidesz.
wald.test(b=coef(var_modell$varresult$d_Consumer),
          Sigma=vcov(var_modell$varresult$d_Consumer), Terms=c(1,4))

#Portmanteau
serial.test(var_modell)

#individual bg test
var_residuals <- as.data.frame(resid(var_modell))
library(lmtest)
lapply(var_residuals, function(i) bgtest(i ~ 1, order = 10))

#unit roots
roots(var_modell)

#cont effect
plot(irf(var_modell, impulse = "d_Business", response = "d_Fidesz", n.ahead = 15, ortho = TRUE))

cor(GKI_Fidesz[2:nrow(GKI_Fidesz), c("d_Fidesz", "d_Business", "d_Consumer")])

var_modell <- VAR(GKI_Fidesz[2:nrow(GKI_Fidesz),
                             c("d_Fidesz", "d_Business", "d_Consumer")],
                  p = 2,
                  type = "const")
lot(irf(var_modell, impulse = "d_Business", response = "d_Fidesz", n.ahead = 15, ortho = TRUE))


#fevd
fevd(var_modell, n.ahead = 10)

#engle-granger test
library(aTSA)
adf.test(StableCoin$Tether_Gold)
adf.test(StableCoin$USD_Gold)
CointReg <- lm(Tether_Gold ~ USD_Gold, data = StableCoin)
summary(CointReg)
CointReg_Hibatag <- CointReg$residuals
adf.test(CointReg_Hibatag)

#vecm model building
#1
StableCoin$d_Tether <- c(NA, diff(StableCoin$Tether_Gold))
StableCoin$d_USD <- c(NA, diff(StableCoin$USD_Gold))
adf.test(StableCoin$d_Tether)
adf.test(StableCoin$d_USD)

#2
library(vars)
VARselect(StableCoin[2:nrow(StableCoin),c("d_Tether", "d_USD")], lag.max = 10)

#3
install.packages("tsDyn")
library(tsDyn)
my_little_VECM <- VECM(StableCoin[,c("Tether_Gold", "USD_Gold")], lag = 4, r=3)
summary(my_little_VECM) 


#white noise test vecm
vecm_errors <- as.data.frame(resid(my_little_VECM))
str(vecm_errors)

library(lmtest)
lapply(vecm_errors, function(i) bgtest(i ~ 1, order = 10))

acf(vecm_errors$Tether_Gold)
pacf(vecm_errors$Tether_Gold)

#irf vecm
plot(irf(my_little_VECM, impulse = "USD_Gold", response = "Tether_Gold", n.ahead = 10, ortho = TRUE))

#johansen
Rates$Date <- NULL
library(urca)
joh_test <- ca.jo(Rates, type="eigen", K=2, ecdet="const", spec="longrun")
summary(joh_test)

#arch, garch intro
set.seed(1992)
data <- rnorm(n = 1000, mean = 0, sd = 1)
hist(data)
data <- data * 10

# average
mean(data)
sd(data)
data <- data + 5

# average
mean(data)
sd(data)
zoo

library(zoo)
intc <- read.zoo("intc.csv", header = TRUE, sep = ",", format = "%Y-%m", FUN = as.yearmon)
str(intc)
plot(intc, main = "Monthly returns of Intel Corporation", xlab = "Date", ylab = "Return in percent")


#garch adf
library(aTSA)
adf.test(as.numeric(intc))
acf(intc)
library(lmtest)
bgtest(intc~1, order=30)
acf(intc^2)
pacf(intc^2)

#archtest
library(FinTS)
ArchTest(intc)

#estimation of the garch model
library(rugarch)
garch11_spec <- ugarchspec(mean.model = list(armaOrder = c(0, 0)),
                           variance.model = list(model = "sGARCH",
                                                 garchOrder = c(1, 1)),
                           distribution.model = "norm")
garch11_fit <- ugarchfit(spec = garch11_spec, data = intc)
garch11_fit
garch11_fit@fit$robust.matcoef

infocriteria(garch11_fit)

stdev <- sigma(garch11_fit)
plot(stdev)

#VaR
garch11_roll <- ugarchroll(garch11_spec,
                           intc,
                           n.start = 120, refit.every = 12,
                           refit.window = "moving",
                           calculate.VaR = TRUE, VaR.alpha = 0.01)
report(garch11_roll, type = "VaR", VaR.alpha = 0.01)

plot 
# First we retrieve the predicted VaR values and convert them into a type zoo time series
intc_VaR <- zoo(garch11_roll@forecast$VaR[,1]) # Column 1 contains the estimated VaRs

# We also set the corresponding year-month data for the VaR data based on the ugarchroll object
# using the index function.
index(intc_VaR) <- as.yearmon(rownames(garch11_roll@forecast$VaR))

# The previous steps can also be used to extract real data, which are also included
# in the ugarchroll object
# This is needed because we started the VaR calculation from January 1983 and not from January 1973,
# and that's how the actual data on the graph equals the calculated Var.
intc_actual <- zoo(garch11_roll@forecast$VaR[, 2]) # Column 2 contains the real returns
index(intc_actual) <- as.yearmon(rownames(garch11_roll@forecast$VaR))

# Plot the real values with the plot function, then add the VaRs with the red line in the lines function
# Finally, for the sake of cleanliness, we'll set the colour labels with the legends function.
plot(intc_actual, main = "99% VaR Backtesting", xlab = "Date", ylab = "Return/VaR in percent")
lines(intc_VaR, col = "red")
legend("topright", c("Intel return","VaR"), col = c("black","red"), lty = c(1,1))









###################
#                 #
#   Második       #
#       kör       #
#                 #
###################

library(zoo)

df$date <- as.yearqtr(paste(df$year, df$quarter), format = "%Y Q%q")
str(df)
col1 <- "#A9BCD0"    # y1 színe
col2 <- "#FCA311"    # y2 színe

# plot
p1 <- ggplot(df, aes(x = df$date)) +
  
  # vonalak
  geom_line(aes(y = df$Aggregate_nominal, color = "Aggregált Nominális Index"), size = 1) +
  geom_line(aes(y = df$Aggregate_real, color = "Aggregált Reál Index"), size = 1) +
  # manuális színek legendával
  scale_color_manual(name = "Sorok", values = c("Aggregált Nominális Index" = col1, "Aggregált Reál Index" = col2)) +
  labs(x = "Idő", y = "érték", title = "Két vonal egy ploton + háttérsáv") +
  theme_minimal()

ggsave("ggplot_transparent.png", p1, bg = "transparent")
getwd()

library(ggplot2)
plot1 <- plot(df$date, df$Aggregate_nominal, type = "l")
plot2 <- plot(df$date, df$Aggregate_real, type = "l")
plot3 <- plot(df$date, df$Budapest_real, type = "l")
plot4 <- plot(df$date, df$Cities_real, type = "l")
plot5 <- plot(df$date, df$Cities_del_alfold_real, type = "l")
```
#mivel hosszabb idősorról van szó, és a főbb trendeket szeretnénk vizsgálni, (nem szezonális hatásokat), ezért első körben a reál árakat használjuk. (Mert a nominális trendet az infláció is hajtja, ami félrevezető lehet.)

df$t <- 1:96
df$quarter <- as.factor(df$quarter)
df$quarter <- relevel(df$quarter, ref="Q4")

det_m1 <- lm(Budapest_real ~ t + quarter, data = df)
summary(det_m1)

df$Y_hat <- det_m1$fitted.values
df$residuals <- det_m1$residuals
ggplot(df, aes(x=date)) +
  geom_line(aes(y = residuals), size=1)

# na ez gatya eddig

library(lmtest)

acf(df$Budapest_real)
pacf(df$Budapest_real)


bgtest(df$Budapest_real ~ 1, order = 19)

library(strucchange)

# modell definiálása a töréspont-kereséshez
bp <- breakpoints(Budapest_real ~ t, data = df, breaks = 4)

# töréspontok lekérése
bp <- bp_model
summary(bp)
bp <- breakpoints(Budapest_real ~ t, data = df, breaks = 3)
summary(bp)

library(zoo)
library(dplyr)
library(broom)

df$segment <- breakfactor(bp)

df_trends <- df %>%
  group_by(segment) %>%
  do({
    model <- lm(Budapest_real ~ t, data = .)
    augment(model)
  }) %>%
  ungroup()

# trendet és szegmenst visszacsatoljuk
df$trend <- df_trends$.fitted
df$segment <- df_trends$segment

# exportálás töréspontokkal együtt
trend_export <- df %>%
  select(t, segment, trend) %>%
  mutate(date = as.yearqtr(t)) %>%
  select(date, segment, trend)

write.csv(trend_export, "trend_with_breaks.csv", row.names = FALSE)

getwd()

library(strucchange)
library(dplyr)
library(broom)
library(zoo)

# --- 1. töréspontok becslése ---
bp <- breakpoints(Budapest_real ~ t, data = df)
summary(bp)

# --- 2. szegmensek hozzárendelése ---
df$segment <- breakfactor(bp)

# Ellenőrzés: most már látnod kell, hogy df$segment létezik
table(df$segment)

# --- 3. szegmensenkénti trendek illesztése ---
df_trends <- df %>%
  group_by(segment) %>%
  do({
    model <- lm(Budapest_real ~ t, data = .)
    augment(model)
  }) %>%
  ungroup()

# --- 4. trend és szegmens visszacsatolása ---
df$trend <- df_trends$.fitted
df$segment <- df_trends$segment

# --- 5. exportálás töréspontokkal együtt ---
trend_export <- df %>%
  select(date, t, segment, trend)

write.csv(trend_export, "trend_with_breaks.csv", row.names = FALSE)

library(ggplot2)
bp <- breakpoints(Koz_real ~ t, data = df, breaks = 3)
summary(bp)

# --- 2. szegmensek hozzárendelése ---
df$segment <- breakfactor(bp)

# Ellenőrzés: most már látnod kell, hogy df$segment létezik
table(df$segment)

# --- 3. szegmensenkénti trendek illesztése ---
df_trends <- df %>%
  group_by(segment) %>%
  do({
    model <- lm(Koz_real ~ t, data = .)
    augment(model)
  }) %>%
  ungroup()

# --- 4. trend és szegmens visszacsatolása ---
df$trend <- df_trends$.fitted
df$segment <- df_trends$segment

# --- 5. exportálás töréspontokkal együtt ---
trend_export <- df %>%
  select(date, t, segment, trend)

write.csv(trend_export, "trend_with_breaks.csv", row.names = FALSE)


ggplot(df, aes(x = t, y = Koz_real)) +
  geom_line(color = "darkblue", size = 1.5) +
  geom_line(aes(y = trend), color = "magenta", size = 1) +
  geom_vline(xintercept = bp$breakpoints[!is.na(bp$breakpoints)],
             linetype = "dashed", color = "black") +
  theme_minimal(base_size = 14) +
  labs(title = "Töréspontok és szakaszonkénti trendek",
       x = "Idő", y = "Koz_real")

library(dplyr)
library(broom)

df$segment <- breakfactor(bp)

beták <- df %>%
  group_by(segment) %>%
  do(tidy(lm(Budapest_real ~ t, data = .))) %>%
  ungroup()

library(lmtest)
df_trends %>%
  group_by(segment) %>%
  summarise(durbin_watson = dwtest(lm(Budapest_real ~ t, data = cur_data()))$statistic)

df_trends %>%
  group_by(segment) %>%
  summarise(shapiro_p = shapiro.test(.resid)$p.value)

library(mFilter)

# Tegyük fel, hogy a negyedéves lakásár index sorod neve:
# house_ts (class = ts, 2001 Q1–2024 Q4)

library(zoo)

house_ts <- ts(df$Aggregate_real, start = c(2001, 1), frequency = 4)
df <- data.frame(
  date = as.yearqtr(time(house_ts)),
  value = as.numeric(house_ts)
)

hp <- hpfilter(house_ts, freq = 1600)

# Adatkeret készítése
df <- data.frame(
  date = as.yearqtr(time(house_ts)),   # negyedéves dátum
  value = as.numeric(house_ts),
  trend = as.numeric(hp$trend),
  cycle = as.numeric(hp$cycle)
)

# Válságidőszakok: 2008–2009 (globális pénzügyi), 2020 (COVID)
crisis <- df$date >= as.yearqtr("2008 Q1") & df$date <= as.yearqtr("2009 Q4") |
  df$date >= as.yearqtr("2020 Q1") & df$date <= as.yearqtr("2022 Q4")

t.test(df$cycle[crisis], df$cycle[!crisis],
       alternative = "two.sided")

# T-próba
t.test(df$cycle[crisis], df$cycle[!crisis], alternative = "greater")

library(ggplot2)
hpplot <- ggplot(df, aes(x = date, y = cycle)) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  geom_rect(aes(xmin = as.yearqtr("2008 Q1"), xmax = as.yearqtr("2009 Q4"),
                ymin = -Inf, ymax = Inf), fill = "#d7f0b9", alpha = 0.1, inherit.aes = FALSE) +
  geom_rect(aes(xmin = as.yearqtr("2020 Q1"), xmax = as.yearqtr("2022 Q4"),
                ymin = -Inf, ymax = Inf), fill = "#d7f0b9", alpha = 0.1, inherit.aes = FALSE) +
  geom_line(size = 1, color = "#4caec0") +
  labs(title = "Ciklikus komponens (HP-szűrő)",
       y = "Eltérés a trendtől", x = "Év–negyedév") +
  theme_minimal()

ggsave("ggplot.png", hpplot, bg = "transparent")

hpplot

range(df$date)
table(crisis)

library(ggplot2)
library(zoo)

hpplot <- ggplot(df, aes(x = date, y = cycle)) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  geom_rect(aes(xmin = as.yearqtr("2008 Q1"), xmax = as.yearqtr("2009 Q4"),
                ymin = -Inf, ymax = Inf), fill = "#d7f0b9", alpha = 0.1, inherit.aes = FALSE) +
  geom_rect(aes(xmin = as.yearqtr("2020 Q1"), xmax = as.yearqtr("2022 Q4"),
                ymin = -Inf, ymax = Inf), fill = "#d7f0b9", alpha = 0.1, inherit.aes = FALSE) +
  geom_line(size = 1, color = "#4caec0") +
  labs(
    title = "Ciklikus komponens (HP-szűrő)",
    y = "Eltérés a trendtől",
    x = "Év–negyedév"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(
      family = "Montserrat",         # betűtípus
      face = "bold",            # félkövér
      color = "#ffffff",        # szín (pl. sötétkék)
      size = 16,                # betűméret
      hjust = 0.5               # középre igazítás
    ),
    axis.title.x = element_text(
      family = "Montserrat",
      color = "#ffffff",
      size = 13,
      face = "bold"
    ),
    axis.title.y = element_text(
      family = "Montserrat",
      color = "#ffffff",
      size = 13,
      face = "bold"
    ),
    axis.text = element_text(
      family = "Montserrat",
      color = "#ffffff",
      size = 11
    )
  )

ggsave("ggplot.png", hpplot, bg = "transparent")

hpplot

hpplot <- ggplot(df, aes(x = date, y = cycle)) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  geom_rect(aes(xmin = as.yearqtr("2008 Q1"), xmax = as.yearqtr("2009 Q4"),
                ymin = -Inf, ymax = Inf), fill = "#c1ffaf", alpha = 0.1, inherit.aes = FALSE) +
  geom_rect(aes(xmin = as.yearqtr("2020 Q1"), xmax = as.yearqtr("2022 Q4"),
                ymin = -Inf, ymax = Inf), fill = "#c1ffaf", alpha = 0.1, inherit.aes = FALSE) +
  geom_line(size = 1, color = "#4caec0") +
  labs(
    title = "Ciklikus komponens (HP-szűrő)",
    y = "Eltérés a trendtől",
    x = "Év–negyedév"
  ) +
  geom_line(size = 1, color = "#4caec0") +
  theme_minimal() +
  theme(
    # Szövegek
    plot.title = element_text(
      family = "Montserrat",
      face = "bold",
      color = "#ffffff",
      size = 16,
      hjust = 0.5
    ),
    axis.title.x = element_text(
      family = "Montserrat",
      color = "#ffffff",
      size = 13,
      face = "bold"
    ),
    axis.title.y = element_text(
      family = "Montserrat",
      color = "#ffffff",
      size = 13,
      face = "bold"
    ),
    axis.text = element_text(
      family = "Montserrat",
      color = "#ffffff",
      size = 11
    ),
    
    # Itt jön a lényeg – a "kockák" (grid) halványítása
    panel.grid.major = element_line(color = "#777777", linewidth  = 0.3),  # világosabb vonalak
    panel.grid.minor = element_line(color = "#555555", linewidth  = 0.2)   # még halványabb
  )

ggsave("ggplot.png", hpplot, bg = "transparent")

library(ggplot2)
hpplot <- ggplot(df, aes(x = date, y = cycle)) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  geom_rect(aes(xmin = as.yearqtr("2008 Q1"), xmax = as.yearqtr("2009 Q4"),
                ymin = -Inf, ymax = Inf), fill = "#d7f0b9", alpha = 0.1, inherit.aes = FALSE) +
  geom_rect(aes(xmin = as.yearqtr("2020 Q1"), xmax = as.yearqtr("2022 Q4"),
                ymin = -Inf, ymax = Inf), fill = "#d7f0b9", alpha = 0.1, inherit.aes = FALSE) +
  geom_line(size = 1, color = "#4caec0") +
  labs(title = "Ciklikus komponens (HP-szűrő)",
       y = "Eltérés a trendtől", x = "Év–negyedév") +
  theme_minimal()

hpplot <- ggplot(df, aes(x = date, y = cycle)) +
  # 0-szint – élesen fehér, vastag vonal
  geom_hline(yintercept = 0, color = "white", size = 1, linetype = "solid") +
  
  # recessziós időszakok
  geom_rect(aes(xmin = as.yearqtr("2008 Q1"), xmax = as.yearqtr("2009 Q4"),
                ymin = -Inf, ymax = Inf), fill = "#d7f0b9", alpha = 0.1, inherit.aes = FALSE) +
  geom_rect(aes(xmin = as.yearqtr("2020 Q1"), xmax = as.yearqtr("2022 Q4"),
                ymin = -Inf, ymax = Inf), fill = "#d7f0b9", alpha = 0.1, inherit.aes = FALSE) +
  
  # ciklikus komponens vonal
  geom_line(size = 1, color = "#4caec0") +
  
  labs(
    title = "Ciklikus komponens (HP-szűrő)",
    y = "Eltérés a trendtől",
    x = "Év–negyedév"
  ) +
  
  theme_minimal() +
  theme(
    # --- Szövegek ---
    plot.title = element_text(
      family = "Montserrat",
      face = "bold",
      color = "#ffffff",
      size = 16,
      hjust = 0.5
    ),
    axis.title.x = element_text(
      family = "Montserrat",
      color = "#ffffff",
      size = 13,
      face = "bold"
    ),
    axis.title.y = element_text(
      family = "Montserrat",
      color = "#ffffff",
      size = 13,
      face = "bold"
    ),
    axis.text = element_text(
      family = "Montserrat",
      color = "#ffffff",
      size = 11
    ),
    
    # --- Háttér grid ---
    panel.grid.major = element_line(color = "#333333", size = 0.3),  # halvány „kockák”
    panel.grid.minor = element_line(color = "#222222", size = 0.2),  # még finomabb
    panel.background = element_rect(fill = "transparent", color = NA) # átlátszó háttér
  )

ggsave("ggplot.png", hpplot, bg = "transparent")




A ciklikus komponens (HP-cycle) átlaga a válságévekben nem különbözik a nem-válságos időszakok átlagától.
→ Azaz:
  
  H0: átlag krízis=átlag normál

Alternatíva (H₁):
  A válságos időszakok alatt a ciklikus komponens szignifikánsan alacsonyabb (negatívabb), tehát az árindex trend alá esik.


png("C:/Users/Név/Desktop/plot_transparent.png", bg = "transparent")
plot(1:10)
dev.off()



###################
#                 #
#   Harmadik      #
#       kör       #
#                 #
###################








###################
#                 #
#   Gyuszi        #
#                 #
#                 #
###################

library(nnet)
model <- multinom(Species ~ Sepal.Length + Sepal.Width, data = iris)

predict(model_lm, new_data, interval = "prediction", level = 0.95)

rm(list=ls())
setwd("C:/Users/ogyj2/Desktop/Corvinus/suli/3. felev/öko1/Madari")

df <- readxl::read_excel("wage1.xls")

###GGPLOT
library(ggplot2)

#pontdiagram
ggplot(data = df, aes(y = wage, x = exper)) +
  geom_point(color = "black") +
  geom_smooth(method = "loess", color = "blue") + #trend, loess
  geom_smooth(method = "lm", color = "red") + #lm vonal illesztés
  theme_minimal() + #esztétikus theme
  theme(text = element_text(family = "Times New Roman", face = "bold")) +
  labs(y = "Y tengely cím",
       x = "X tengely cím",
       title = "cím",
       caption = "forrás"
  )

#gyakoriság
ggplot(data = df, aes(x = wage)) +
  geom_histogram(aes(y = after_stat(density))) + #rárakunk egy density-t
  geom_density(color = "yellow", linewidth = 1)

#halmozott oszlopdiagram - közepesen működik
ggplot(df, aes(x = female, y = wage, fill = married)) +
  geom_col(position = "fill") +
  scale_y_continuous(labels = scales::percent) +
  labs(x = NULL, y = "Share", fill = NULL) +
  theme_minimal()

#több vonal
ggplot(df, aes(x = date, y = y, colour = series, group = series)) + # itt az x az idő, y az amiben méred pl GDP és a groups az pedig ami alapján szétbontsa a long adatot, pl országonként
  geom_line(linewidth = 1) +
  geom_point(size = 1.5) +
  labs(x = NULL, y = "Y", colour = NULL) +
  theme_minimal()

#modellsummary
modelsummary(
  list("Baseline" = m1, "Extended" = m2),
  stars = TRUE,
  statistic = c("std.error", "p.value"),
  output = "modellsum.html"
)
webshot2::webshot("modellsum.html", file = "modellsum.png")

###keresztmetszeti adatok
##PCA
library(tidyverse)
gepi_fokomponens <-  prcomp(numericvariables, center = T, scale = T)
summary(gepi_fokomponens)
fat <-cbind(fat, gepi_fokomponens$x[, 1]) #hozzáadjuk az első főkomponens értékeit külön

##corrplot színes, számokkal
corrplot::corrplot(cor(proba), method = "color", addCoef.col = "black", number.cex = 0.2)

#részletes modellcuccok
broom::glance(zsirmodell)

##modellszelekió
BIC()
AIC()
##wald F-test
anova(alapmodell, modell_uj)

##logit
glm(Survived ~ Age + Fare, family = binomial(link='logit'), data = titanic)
#coefek értelmezése logit modell esetén
exp(modelllogit$coefficients)






Gyula
library(dplyr)

df <- df %>%
  rename(new_name = old_name)


