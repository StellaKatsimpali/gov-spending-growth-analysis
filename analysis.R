library(readxl)
library(dplyr)
library(tidyr)
library(stringr)
library(urca)
install.packages("vars")
library(vars)
install.packages('caTools')
library(caTools)
library(lmtest)
install.packages('dynlm')
library(dynlm)
#Φόρτωση δεδομένων
GDP_data <- read_excel('C:/Οικονομετρία 2/Ergasia R/GDP data.xlsx')
GE_data  <- read_excel('C:/Οικονομετρία 2/Ergasia R/Government expenditure(%of gdp) data.xlsx')

#Φιλτράρισμα για Ελλάδα και Γερμανία
GDP_data2 <- GDP_data %>%
  filter(str_trim(Column4) == "NY.GDP.MKTP.KD",
         str_trim(`Data Source`) %in% c("Greece", "Germany"))

GE_data2 <- GE_data %>%
  filter(str_trim(Column4) == "NE.CON.GOVT.ZS",
         str_trim(`Data Source`) %in% c("Greece", "Germany"))

#Pivot και Assign Years
years <- 1970:2023

GDP_data2 <- GDP_data2 %>%
  pivot_longer(cols = 15:68, names_to="YearCol", values_to = "GDP") %>%
  mutate(Year = rep(years, times = nrow(.)/length(years)))

GE_data2 <- GE_data2 %>%
  pivot_longer(cols = 15:68, names_to="YearCol", values_to = "GovExp") %>%
  mutate(Year = rep(years, times = nrow(.)/length(years)))

# Δημιουργία ts objects
# Ελλάδα
gdp_gr    <- ts(GDP_data2$GDP[GDP_data2$`Data Source`=="Greece"], start=1970, frequency=1)
govexp_gr <- ts(GE_data2$GovExp[GE_data2$`Data Source`=="Greece"], start=1970, frequency=1)

# Γερμανία
gdp_de    <- ts(GDP_data2$GDP[GDP_data2$`Data Source`=="Germany"], start=1970, frequency=1)
govexp_de <- ts(GE_data2$GovExp[GE_data2$`Data Source`=="Germany"], start=1970, frequency=1)

#Έλεγχος NA
sum(is.na(gdp_gr)); sum(is.na(govexp_gr))
sum(is.na(gdp_de)); sum(is.na(govexp_de))

#Λογαριθμοποίηση
log_gdp_gr    <- log(gdp_gr)
log_gdp_de    <- log(gdp_de)
log_govexp_gr <- log(govexp_gr)
log_govexp_de <- log(govexp_de)

#plots
par(mfrow=c(2,2))
plot(log_gdp_gr, type='l', main="Log GDP Greece", ylab="log(GDP)", xlab="Year")
plot(log_gdp_de, type='l', main="Log GDP Germany", ylab="log(GDP)", xlab="Year")
plot(log_govexp_gr, type='l', main="Log GovExp Greece", ylab="log(GovExp)", xlab="Year")
plot(log_govexp_de, type='l', main="Log GovExp Germany", ylab="log(GovExp)", xlab="Year")
par(mfrow=c(1,1))

#Περιγραφική στατιστική
summary(log_gdp_gr); summary(log_gdp_de)
summary(log_govexp_gr); summary(log_govexp_de)

#Unit Root Test (ADF)
adf_gdp_gr <- ur.df(log_gdp_gr, type='trend', selectlags='AIC')
adf_gdp_de <- ur.df(log_gdp_de, type='trend', selectlags='AIC')
adf_govexp_gr <- ur.df(log_govexp_gr, type='drift', selectlags='AIC')
adf_govexp_de <- ur.df(log_govexp_de, type='drift', selectlags='AIC')

summary(adf_gdp_gr)
summary(adf_gdp_de)
summary(adf_govexp_gr)
summary(adf_govexp_de)

#Διαφορές για στάσιμες σειρές
dlog_gdp_gr    <- diff(log_gdp_gr)
dlog_gdp_de    <- diff(log_gdp_de)
dlog_govexp_gr <- diff(log_govexp_gr)
dlog_govexp_de <- diff(log_govexp_de)

#Unit Root Test (ADF) για πρώτες διαφορές
adf_dlog_gdp_gr    <- ur.df(dlog_gdp_gr, type='drift', selectlags='AIC')
adf_dlog_gdp_de    <- ur.df(dlog_gdp_de, type='drift', selectlags='AIC')
adf_dlog_govexp_gr <- ur.df(dlog_govexp_gr, type='drift', selectlags='AIC')
adf_dlog_govexp_de <- ur.df(dlog_govexp_de, type='drift', selectlags='AIC')

#αποτελέσματα
summary(adf_dlog_gdp_gr)
summary(adf_dlog_gdp_de)
summary(adf_dlog_govexp_gr)
summary(adf_dlog_govexp_de)

#Engle-Granger Cointegration Test
# Ελλάδα
eg_gr <- lm(log_gdp_gr ~ log_govexp_gr)
resid_gr <- residuals(eg_gr)
eg_adf_gr <- ur.df(resid_gr, type='none', selectlags='AIC')
summary(eg_adf_gr)

# Γερμανία
eg_de <- lm(log_gdp_de ~ log_govexp_de)
resid_de <- residuals(eg_de)
eg_adf_de <- ur.df(resid_de, type='none', selectlags='AIC')
summary(eg_adf_de)

#antistrofos elegxos
eg_de2 <- lm(log_govexp_de ~ log_gdp_de)
resid_de2 <- residuals(eg_de2)
eg_adf_de2 <- ur.df(resid_de2, type="none", selectlags="AIC")
summary(eg_adf_de2)

#Johansen Cointegration Test
data_gr <- cbind(log_gdp_gr, log_govexp_gr)
data_de <- cbind(log_gdp_de, log_govexp_de)

# Επιλογή lag βάσει VAR 
lag_gr <- VARselect(data_gr, lag.max=5, type="const")$selection["AIC(n)"]
lag_de <- VARselect(data_de, lag.max=5, type="const")$selection["AIC(n)"]

#Johansen Cointegration Test για Ελλάδα
joh_gr <- ca.jo(data_gr, type="trace", ecdet="const", K=lag_gr)
summary(joh_gr)

#Johansen Cointegration Test για Γερμανία
joh_de <- ca.jo(data_de, type="trace", ecdet="const", K=lag_de)
summary(joh_de)

#Μακροχρόνια σχέση (Engle–Granger)
eg_gr <- lm(log_gdp_gr ~ log_govexp_gr)
resid_gr <- residuals(eg_gr)  # Αυτό είναι το ECT (Error Correction Term)

#Δημιουργία πρώτων διαφορών (βραχυχρόνια μεταβολή)
dlog_gdp_gr    <- diff(log_gdp_gr)
dlog_govexp_gr <- diff(log_govexp_gr)

#Δημιουργία lag του ECT για ECM
ect_gr <- resid_gr[-1]  

#ECM για Ελλάδα
ecm_gr <- dynlm(dlog_gdp_gr ~ dlog_govexp_gr + ect_gr)
summary(ecm_gr)

#Γερμανία (αντίστροφη σχέση: GDP → GovExp) 
#Μακροχρόνια σχέση (Engle–Granger)
eg_de <- lm(log_govexp_de ~ log_gdp_de)
resid_de <- residuals(eg_de)  # ECT

#Πρώτες διαφορές
dlog_govexp_de <- diff(log_govexp_de)
dlog_gdp_de    <- diff(log_gdp_de)

#Lag του ECT
ect_de <- resid_de[-1]

#ECM για Γερμανία
ecm_de <- dynlm(dlog_govexp_de ~ dlog_gdp_de + ect_de)
summary(ecm_de)
 

#Επιλογή lag από VAR
lag_gr <- VARselect(cbind(dlog_gdp_gr, dlog_govexp_gr), lag.max=5, type="const")$selection["AIC(n)"]
lag_de <- VARselect(cbind(dlog_gdp_de, dlog_govexp_de), lag.max=5, type="const")$selection["AIC(n)"]

#vecm
vecm_gr <- cajorls(joh_gr, r = 1)
print("================ VECM ΕΛΛΑΔΑΣ ================")
summary(vecm_gr$rlm)

vecm_de <- cajorls(joh_de, r = 1)

print("================ VECM ΓΕΡΜΑΝΙΑΣ ================")
summary(vecm_de$rlm)

#Greece: Granger Causality
#GovExp -> GDP
granger_gr1 <- grangertest(dlog_gdp_gr ~ dlog_govexp_gr, order = lag_gr)
# GDP -> GovExp
granger_gr2 <- grangertest(dlog_govexp_gr ~ dlog_gdp_gr, order = lag_gr)

#Προβολή αποτελεσμάτων
print("Greece: GovExp -> GDP")
print(granger_gr1)
print("Greece: GDP -> GovExp")
print(granger_gr2)

#Germany: Granger Causality 
#GDP -> GovExp
granger_de1 <- grangertest(dlog_govexp_de ~ dlog_gdp_de, order = lag_de)
#GovExp -> GDP
granger_de2 <- grangertest(dlog_gdp_de ~ dlog_govexp_de, order = lag_de)

#Προβολή αποτελεσμάτων
print("Germany: GDP -> GovExp")
print(granger_de1)
print("Germany: GovExp -> GDP")
print(granger_de2)

