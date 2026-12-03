library(rugarch)

GARCHselection(
  countrydataGPR,
  distributions = c("norm", "snorm", "std", "sstd", "ged", "sged"),
  models = c("sGARCH", "eGARCH", "gjrGARCH", "iGARCH", "TGARCH", "AVGARCH", "NGARCH",
             "NAGARCH", "APARCH", "ALLGARCH"),
  prob = 0.05,
  conf.level = 0.9,
  lag = 20,
  ar = 0,
  ma = 0
)
log_GPR <- diff(countrydataGPR$GPR)
View(log_GPR)
log_GPR<- data.frame(log_GPR)
countrydataGPR$log_GPR <- log_GPR
countrydataGPR <- countrydataGPR[-1, ]
countrydataGPR <- countrydataGPR[, c(1:3, 11, 5:10)]
colnames(countrydataGPR)[4] <- "GPR"
# Save the dataset as an R data file
save(countrydataGPR1, file = "countrydataGPR1.RData")
countrydataGPR1 <-countrydataGPR
VD<- SummaryStatistics(
  countrydataGPR,
  portmanteau = c("Ljung-Box", "Box-Pierce", "Monti"),
  correlation = c("kendall", "spearman", "pearson"),
  nlag = 20,
  digit = 3
)
VD<- SummaryStatistics[["TABLE"]]
View(VD)
VD <- as.data.frame(VD)
library(writexl)
file_path1 <- "C:\\Users\\ml16kaa\\OneDrive - University of Leeds\\Khawlah\\EE\\Data and Results\\Results2\\.xlsx"
write_xlsx(list(VD), path = file_path1)

# Load necessary libraries
library(zoo)
library(rugarch)

# View the returns dataset
returns <- countrydataGPR
View(returns)

# Define a function to fit GARCH and get conditional volatility
fit_garch <- function(data_column, column_name) {
  data <- as.data.frame(data_column)
  
  # Specify the GARCH model
  garch_spec <- ugarchspec(variance.model = list(model = "sGARCH", garchOrder = c(1, 1)),
                           mean.model = list(armaOrder = c(1, 0), include.mean = FALSE))
  
  # Fit the model
  garch_fit <- ugarchfit(spec = garch_spec, data = data)
  print(garch_fit)
  
  # Get conditional volatility
  conditional_volatility <- sigma(garch_fit)
  
  # Plot conditional volatility
  plot(conditional_volatility, xlab = "year", ylab = column_name,
       type = "l", lwd = 1, main = paste(column_name, "price"), col = "red")
  
  return(conditional_volatility)
}

# Apply the function to each relevant column of the returns dataset
columns <- list("Global Clean Energy" = returns[,-c(2:10)],
                "Oil Price" = returns[,-c(3:10)],
                "CO2 Emissions" = returns[,-c(4:10)],
                "GPR" = returns[,-c(5:10)],
                "Saudi" = returns[,-c(6:10)],
                "UAE" = returns[,-c(7:10)],
                "Kuwait" = returns[,-c(8:10)],
                "Qatar" = returns[,-c(9:10)],
                "Oman" = returns[,-10],
                "Bahrain" = returns[,-c(1:9)])

conditional_volatility_list <- lapply(names(columns), function(col_name) {
  fit_garch(columns[[col_name]], col_name)
})

# Combine all the conditional volatilities into one data frame
combined_data <- do.call(cbind, conditional_volatility_list)
colnames(combined_data) <- names(columns)
View(combined_data)

# Save the combined data
saveRDS(combined_data, file = "GARCH.Rds")
GARCH <- as.zoo(combined_data)

EXAPLE for Garch volatility from youtube 
#install.packages(rugarch) 

library(rugarch) 



#Check ACF and PACF: E9 

acf(dlnrwti) 

pacf(dlnrwti) 



#estimate ARMA models 

#I don't recreate the tables here 

ar1<-arima(dlnrwti,order = c(1,0,0)) 

print(ar1) 

arma11<-arima(dlnrwti,order = c(1,0,1)) 

print(arma11) 



g1<-ugarchspec(variance.model=list(model="sGARCH",garchOrder=c(1,1)),mean.model=list(armaOrder=c(1,0)),distribution.model="std") 

#fit model 

garch11<-ugarchfit(g1,data = dlnrwti) 

#examine coefficients and model 

garch11@model$pars 

print(coef(garch11)) 



#Create GARCH series and plot: E13 

vol1 <- ts(garch11@fit$sigma^2,end=c(2016,9),frequency = 12) 

ts.plot(vol1,xlab="",yab="",main="Real WTI Volatility, GARCH(1,1)") 



####GARCH###
View(returns)
library(zoo)
returns <- countrydataGPR
##CE##
C<-countrydataGPR[,-c(2:10)]
C<-as.data.frame(C)
View(C)
install.packages("rugrarch")
library(rugarch)

ar1<-arima(C,order = c(1,0,0)) 
print(ar1) 
arma11<-arima(C,order = c(1,0,1)) 
print(arma11) 
g1<-ugarchspec(variance.model=list(model="sGARCH",garchOrder=c(1,1)),mean.model=list(armaOrder=c(1,0)),distribution.model="std") 
#fit model 
garch11<-ugarchfit(g1,data = C) 
#examine coefficients and model 
garch11@model$pars 
print(coef(garch11)) 
#Create GARCH series and plot: E13 
vol1 <- ts(garch11@fit$sigma^2) 
ts.plot(vol1,xlab="",yab="",main="Real WTI Volatility, GARCH(1,1)") 

# Create GARCH volatility series as zoo
vol1 <- zoo(garch11@fit$sigma^2)
index(C) <- as.Date(index(C))
# Plot the volatility series using zoo's plotting functions
plot(vol1, xlab = "Date", ylab = "Volatility", main = "Real WTI Volatility, GARCH(1,1)", type = "l")
----


plot2
#oil price 
O<-returns[,-c(3:10)]
O<-O[,-1]
O<-as.data.frame(O)
View(O)

ar1<-arima(O,order = c(1,0,0)) 
print(ar1) 
arma11<-arima(O,order = c(1,0,1)) 
print(arma11) 
g1<-ugarchspec(variance.model=list(model="sGARCH",garchOrder=c(1,1)),mean.model=list(armaOrder=c(1,0)),distribution.model="std") 
#fit model 
garch12<-ugarchfit(g1,data = O) 
#examine coefficients and model 
garch12@model$pars 
print(coef(garch12)) 
#Create GARCH series and plot: E13 
vol2 <- ts(garch12@fit$sigma^2) 
ts.plot(vol2,xlab="",yab="",main="Real WTI Volatility, GARCH(1,1)") 

plot3
#CO2 emissions
E<-countrydataGPR[,-c(4:10)]
E<-E[,-c(1:2)]
E<-as.data.frame(E)
View(E)

ar1<-arima(E,order = c(1,0,0)) 
print(ar1) 
arma11<-arima(E,order = c(1,0,1)) 
print(arma11) 
g1<-ugarchspec(variance.model=list(model="sGARCH",garchOrder=c(1,1)),mean.model=list(armaOrder=c(1,0)),distribution.model="std") 
#fit model 
garch13<-ugarchfit(g1,data = E) 
#examine coefficients and model 
garch13@model$pars 
print(coef(garch13)) 
#Create GARCH series and plot: E13 
vol3 <- ts(garch13@fit$sigma^2) 
ts.plot(vol3,xlab="",yab="",main="CO2 emission price, GARCH(1,1)") 


plot3
###GPR##
GPR<-countrydataGPR[,-c(5:10)]
GPR<-GPR[,-c(1:3)]
GPR<-as.data.frame(GPR)
View(GPR)

ar1<-arima(GPR,order = c(1,0,0)) 
print(ar1) 
arma11<-arima(GPR,order = c(1,0,1)) 
print(arma11) 
g1<-ugarchspec(variance.model=list(model="sGARCH",garchOrder=c(1,1)),mean.model=list(armaOrder=c(1,0)),distribution.model="std") 
#fit model 
garch14<-ugarchfit(g1,data = GPR) 
#examine coefficients and model 
garch14@model$pars 
print(coef(garch14)) 
#Create GARCH series and plot: E13 
vol4 <- ts(garch14@fit$sigma^2) 
ts.plot(vol4,xlab="",yab="",main="GPR, GARCH(1,1)") 

##Saudi ##
S<-countrydataGPR[,-c(6:10)]
S<-S[,-c(1:4)]
S<-as.data.frame(S)
View(S)
library(rugarch)

ar1<-arima(S,order = c(1,0,0)) 
print(ar1) 
arma11<-arima(S,order = c(1,0,1)) 
print(arma11) 
g1<-ugarchspec(variance.model=list(model="sGARCH",garchOrder=c(1,1)),mean.model=list(armaOrder=c(1,0)),distribution.model="std") 
#fit model 
garch15<-ugarchfit(g1,data = S) 
#examine coefficients and model 
garch15@model$pars 
print(coef(garch15)) 
#Create GARCH series and plot: E13 
vol5 <- ts(garch15@fit$sigma^2) 
ts.plot(vol5,xlab="",yab="",main="Saudi Market, GARCH(1,1)") 

##UAE 
U<-countrydataGPR[,-c(7:10)]
U<-U[,-c(1:5)]
U<-as.data.frame(U)
View(U)
ar1<-arima(U,order = c(1,0,0)) 
print(ar1) 
arma11<-arima(U,order = c(1,0,1)) 
print(arma11) 
g1<-ugarchspec(variance.model=list(model="sGARCH",garchOrder=c(1,1)),mean.model=list(armaOrder=c(1,0)),distribution.model="std") 
#fit model 
garch16<-ugarchfit(g1,data = U) 
#examine coefficients and model 
garch16@model$pars 
print(coef(garch16)) 
#Create GARCH series and plot: E13 
vol6 <- ts(garch16@fit$sigma^2) 
ts.plot(vol6,xlab="",yab="",main="UAE Market, GARCH(1,1)") 
###Kuwait###
K<-countrydataGPR[,-c(8:10)]
K<-K[,-c(1:6)]
K<-as.data.frame(K)
View(K)
library(rugarch)
ar1<-arima(K,order = c(1,0,0)) 
print(ar1) 
arma11<-arima(K,order = c(1,0,1)) 
print(arma11) 
g1<-ugarchspec(variance.model=list(model="sGARCH",garchOrder=c(1,1)),mean.model=list(armaOrder=c(1,0)),distribution.model="std") 
#fit model 
garch17<-ugarchfit(g1,data = K) 
#examine coefficients and model 
garch17@model$pars 
print(coef(garch17)) 
#Create GARCH series and plot: E13 
vol7 <- ts(garch17@fit$sigma^2) 
ts.plot(vol7,xlab="",yab="",main="Kuwait Market, GARCH(1,1)") 
##Qatar###
Q<-countrydataGPR[,-c(9:10)]
Q<-Q[,-c(1:7)]
Q<-as.data.frame(Q)
View(Q)
library(rugarch)
ar1<-arima(Q,order = c(1,0,0)) 
print(ar1) 
arma11<-arima(Q,order = c(1,0,1)) 
print(arma11) 
g1<-ugarchspec(variance.model=list(model="sGARCH",garchOrder=c(1,1)),mean.model=list(armaOrder=c(1,0)),distribution.model="std") 
#fit model 
garch18<-ugarchfit(g1,data = Q) 
#examine coefficients and model 
garch18@model$pars 
print(coef(garch18)) 
#Create GARCH series and plot: E13 
vol8 <- ts(garch18@fit$sigma^2) 
ts.plot(vol8,xlab="",yab="",main="Qatar Market, GARCH(1,1)") 
#Oman##
M<-countrydataGPR[,-10]
M<-M[,-c(1:8)]
M<-as.data.frame(M)
View(M)
library(rugarch)
ar1<-arima(M,order = c(1,0,0)) 
print(ar1) 
arma11<-arima(M,order = c(1,0,1)) 
print(arma11) 
g1<-ugarchspec(variance.model=list(model="sGARCH",garchOrder=c(1,1)),mean.model=list(armaOrder=c(1,0)),distribution.model="std") 
#fit model 
garch19<-ugarchfit(g1,data = M) 
#examine coefficients and model 
garch19@model$pars 
print(coef(garch19)) 
#Create GARCH series and plot: E13 
vol9 <- ts(garch19@fit$sigma^2) 
ts.plot(vol9,xlab="",yab="",main="Oman Market, GARCH(1,1)") 

#Bahrain##

B<-countrydataGPR[,-c(1:9)]
B<-as.data.frame(B)
View(B)
ar1<-arima(B,order = c(1,0,0)) 
print(ar1) 
arma11<-arima(B,order = c(1,0,1)) 
print(arma11) 
g1<-ugarchspec(variance.model=list(model="sGARCH",garchOrder=c(1,1)),mean.model=list(armaOrder=c(1,0)),distribution.model="std") 
#fit model 
garch20<-ugarchfit(g1,data = B) 
#examine coefficients and model 
garch20@model$pars 
print(coef(garch20)) 
#Create GARCH series and plot: E13 
vol20 <- ts(garch20@fit$sigma^2) 
ts.plot(vol20,xlab="",yab="",main="Oman Market, GARCH(1,1)") 

combined_data <- cbind(vol1, vol2,
                       vol3,vol4,
                       vol5,vol6,
                       vol7,vol8,
                       vol9,vol20)
View(combined_data)
colnames(combined_data) <- c("Clean Energy", "Oil Price", "Emissions Price", "GPR",
                             "Saudi", "UAE", "Kuwait", "Qatar", "Oman", "Bahrain")


# Select D as a vector
D <- GPR[[1]]
D <-row.names(GPR)
# Select M as a data frame
M <- LogData[,2:13]
# Create the zoo object
GARCHdata <- zoo(combined_data, order.by = D)
View(GARCHdata)
save(GARCHdata, file = "GARCHdata.RData")

saveRDS(combined_data, file = "GARCH.Rds")
GARCH<-combined_data
View(GARCH)
GARCH <- as.zoo(combined_data)



# Load zoo library if not already loaded
library(zoo)

# Assign column names to GARCHdata
colnames(GARCHdata) <- c("Clean Energy", "Oil Price", "Emissions Price", "GPR",
                         "Saudi", "UAE", "Kuwait", "Qatar", "Oman", "Bahrain")

# Plot all 10 columns using matplot for zoo object
matplot(index(GARCHdata), coredata(GARCHdata), type="l", lty=1, col=1:10,
        xlab="Time", ylab="Value", main="Multivariate Time Series Plot")

# Add a legend with the appropriate labels
legend("topright", legend=colnames(GARCHdata), col=1:10, lty=1, cex=0.8)




library(zoo)
GARCHc <-GARCH[,-c(4:6)]
GARCHs<-GARCH[,-c(7:12)]
View(GARCHc)
View(GARCHs)
library(ConnectednessApproach)
dca1 = ConnectednessApproach(GARCHc, 
                             nlag=1, 
                             nfore=10,
                             model="TVP-VAR",
                             connectedness="Time",
                             Connectedness_config=list(TimeConnectedness=list(generalized=TRUE)))

PlotTCI(dca1, ylim=c(0,100))
VD<- dca1[["TABLE"]]
VD <- as.data.frame(VD)
file_path1 <- "Data/GARCH.xlsx"
library(writexl)
write_xlsx(list(VD), path = file_path1)

dca2 = ConnectednessApproach(GARCHs, 
                             nlag=1, 
                             nfore=10,
                             model="TVP-VAR",
                             connectedness="Time",
                             Connectedness_config=list(TimeConnectedness=list(generalized=TRUE)))

PlotTCI(dca2, ylim=c(0,100))
VD2<- dca2[["TABLE"]]
VD2 <- as.data.frame(VD2)
file_path1 <- "Data/GARCHs.xlsx"
library(writexl)
write_xlsx(list(VD2), path = file_path1)



GARCH <-GARCHdata

par("mar")
par(mar=c(2,2,2,2))
par(mfrow=c(3,2))
plot1<-plot(GARCH[,1], xlab = "year", ylab ="CE",
            type = "l", lwd=1, main="Global Clean energy ",
            col="red")
plot1<-plot(GARCH[,2], xlab = "year", ylab ="OP",
            type = "l", lwd=1, main="Oil price",
            col="red")
plot1<- plot(GARCH[,3], xlab = "year", ylab ="GPR",
             type = "l", lwd=1, main="GPR",
             col="red")
plot1<- plot(GARCH[,4], xlab = "year", ylab ="EP",
             type = "l", lwd=1, main="CO2 emission price",
             col="red")

plot1<- plot(GARCH[,5], xlab = "year", ylab ="Saudi",
             type = "l", lwd=1, main="Saudi Stock  Index",
             col="red")
plot1<- plot(GARCH[,6], xlab = "year", ylab ="UAE",
             type = "l", lwd=1, main="Abu Dhabi Stock  Index",
             col="red")
plot1<- plot(GARCH[,7], xlab = "year", ylab ="Kuwait",
             type = "l", lwd=1, main="Kuwait Stock Index",
             col="red")
plot1<- plot(GARCH[,8], xlab = "year", ylab ="Qatar",
             type = "l", lwd=1, main="Qatar Stock Index",
             col="red")
plot1<- plot(GARCH[,9], xlab = "year", ylab ="Oman",
             type = "l", lwd=1, main="Oman Stock Index",
             col="red")
plot1<- plot(GARCH[,10], xlab = "year", ylab ="Bahrain",
             type = "l", lwd=1, main="Bahrain Stock Index",
             col="red")


#GPR
# Assuming your dataset is in a zoo object or a data frame called 'mydata'
# Let's say you want to log-transform the "Oil_Price" variable

# Step 1: Log transformation of Oil Price
mydata$Log_Oil_Price <- log(mydata$Oil_Price)

# Step 2: Check the summary statistics before and after log transformation
summary(mydata$Oil_Price)  # Original Oil Price
summary(mydata$Log_Oil_Price)  # Log-transformed Oil Price

# Step 3: Plot the original and log-transformed series to compare
par(mfrow=c(2,1))  # Plot in 2 rows
plot(mydata$Oil_Price, type = "l", main = "Original Oil Price", ylab = "Oil Price", xlab = "Time")
plot(mydata$Log_Oil_Price, type = "l", main = "Log-Transformed Oil Price", ylab = "Log Oil Price", xlab = "Time")

# Continue your analysis with log-transformed oil price

View(GPR)
GPR <- log(GPR)
GPR$Date <- as.Date(GPR$Date, format = "%Y-%m-%d")
GPR <- as.data.frame(GPR)
# Select D as a vector
D <- GPR[[1]]
# Select M as a data frame
M <- GPR[2]
# Create the zoo object
LogDatazoo <- zoo(M, order.by = D)
library(zoo)
View(LogDatazoo)
plot1 <-plot(GPR[,1],xlab = "year",ylab ="GPR",
             type = "l",lwd=2,main="GPR",
             col="blue")
#unit root test 
install.packages("tseries")  # For the ADF test
library(tseries)
ts_data <- as.ts(GPR)
adf_test <- adf.test(ts_data)
print(adf_test)

#merge the data
# Extract the dates from existing data
common_dates <- index(countrydataGPR)

# Subset zoo_data to keep only observations that match the common dates
filtered_zoo_data <- LogDatazoo[common_dates]

# Merge the filtered zoo data with the original data
merged_data <- merge(GPR, countrydataGPR)

# View or process the merged data
print(merged_data)

# Convert the index of Countrydata to Date if it's in POSIXct
index(countrydataGPR) <- as.Date(index(countrydataGPR))

# Ensure filtered_zoo_data is also of Date class (just in case)
index(filtered_zoo_data) <- as.Date(index(filtered_zoo_data))

# Now merge the two zoo objects
merged_data <- merge(filtered_zoo_data, Countrydata)

# View the merged data
View(merged_data)
# Rename the columns in the merged data
colnames(merged_data) <- c("GPR", "Clean_Energy", "Oil_Price", "Emission_Price")

# View the renamed data
print(merged_data)
# Get the existing column names
current_names <- colnames(merged_data)

# Replace the first four column names with the new ones
current_names[1:4] <- c("GPR", "Clean_Energy", "Oil_Price", "Emission_Price")

# Assign the updated names back to the data
colnames(merged_data) <- current_names

# View the updated data
print(merged_data)
reordered_data <- merged_data[, c("Clean_Energy", "Oil_Price", "Emission_Price", "GPR", current_names[-(1:4)])]
View(reordered_data)
# Save the reordered data as an RData file
save(reordered_data, file = "countrydataGPR.RData")

# Specify the file path for the RData file
file_path1 <- "C:\\Users\\ml16kaa\\OneDrive - University of Leeds\\Khawlah\\EE\\Data and Results\\Results\\countrydataGPR.RData"

# Save the reordered data as an RData file
save(reordered_data, file = file_path1)
countrydataGPR <- reordered_data
View(countrydataGPR)
# Specify the date and the value to fill
date_to_fill <- as.Date("2016-01-04")
value_to_fill <- 133.57  # The value you want to set

# Check if the date exists in the index of the zoo object
if (date_to_fill %in% index(reordered_data)) {
  # Fill the missing value in the GPR column for the specified date
  reordered_data[date_to_fill, "GPR"] <- value_to_fill
} else {
  warning("The specified date is not in the data.")
}

# View the updated data
print(reordered_data)
library(zoo)