install.packages("readxl")
install.packages("zoo")
install.packages("ConnectednessApproach")
library(readxl)
library(zoo)
library(ConnectednessApproach)


# format the date columns
Bahrain$Date <- as.Date(Bahrain$Date, format = "%Y-%m-%d")
Kuwait$Date <- as.Date(Kuwait$Date, format = "%Y-%m-%d")
Oman$Date <- as.Date(Oman$Date, format = "%Y-%m-%d")
Qatar$Date <- as.Date(Qatar$Date, format = "%Y-%m-%d")
Saudi$Date <- as.Date(Saudi$Date, format = "%Y-%m-%d")
UAE$Date <- as.Date(UAE$Date, format = "%Y-%m-%d")
# merge the dataframes
Data<- full_join(Bahrain, Kuwait, Oman, Qatar, by = "Date")
Data <- inner_join(Bahrain, Kuwait, Oman, Qatar, Saudi, UAE, by = "Date")
Data<-full_join(Bahrain, Kuwait, Oman, Qatar, by = "Date", suffix = c("_Bahrain", "_Kuwait", "_Oman","_Qatar"))

temp1 <- full_join(Bahrain, Kuwait, by = "Date", suffix = c("_Bahrain", "_Kuwait"))
temp2 <- full_join(Oman, Qatar, by = "Date", suffix = c("_Oman","_Qatar"))
temp3 <- full_join(Saudi, UAE, by = "Date", suffix = c("_Saudi","_UAE"))

write.csv(myData1, file = "myData1.csv")
# Select D as a vector
D <- LogData[[1]]
# Select M as a data frame
M <- LogData[,2:13]
# Create the zoo object
LogDatazoo <- zoo(M, order.by = D)
View(LogDatazoo)
save(LogDatazoo, file = "LogDatazoo.RData")

#for multiple plots
par("mar")
par(mar=c(2,2,2,2))
par(mfrow=c(3,2))
plot1 <-plot(LogDatazoo[,1],xlab = "year",ylab ="SPGlobalCleanEnergyIndex",
             type = "l",lwd=2,main="SPGlobal Clean Energy Index",
             col="blue")

plot1 <-plot(LogDatazoo[,2],xlab = "year",ylab ="Oil Prices",
             type = "l",lwd=2,main="Oil Price",col="blue")
plot1 <-plot(LogDatazoo[,3],xlab = "year",ylab ="Emission price",
             type = "l",lwd=2, main="Emission price" ,col="blue")

plot1 <-plot(LogDatazoo[,4],xlab = "year",ylab ="Saudi Energy Index",
             type = "l",lwd=2,main="Saudi Energy Index",col="blue")

plot1 <-plot(LogDatazoo[,5],xlab = "year",ylab ="UAE Energy Index",
             type = "l",lwd=2,main="UAE Energy Index",col="blue")
plot1 <-plot(LogDatazoo[,6],xlab = "year",ylab ="Kuwait Energy Index",
             type = "l",lwd=2,main="Kuwait Energy Index",col="blue")


par("mar")
par(mar=c(2,2,2,2))
par(mfrow=c(3,2))
plot1<- plot(LogDatazoo[,7], xlab = "year", ylab ="Saudi",
             type = "l", lwd=2, main="Saudi Stock  Index",
             col="blue")
plot1<- plot(LogDatazoo[,8], xlab = "year", ylab ="UAE",
             type = "l", lwd=2, main="Abu Dhabi Stock  Index",
             col="blue")
plot1<- plot(LogDatazoo[,9], xlab = "year", ylab ="Kuwait",
             type = "l", lwd=2, main="Kuwait Stock Index",
             col="blue")
plot1<- plot(LogDatazoo[,10], xlab = "year", ylab ="Qatar",
             type = "l", lwd=2, main="Qatar Stock Index",
             col="blue")
plot1<- plot(LogDatazoo[,11], xlab = "year", ylab ="Oman",
             type = "l", lwd=2, main="Oman Stock Index",
             col="blue")
plot1<- plot(LogDatazoo[,12], xlab = "year", ylab ="Bahrain",
             type = "l", lwd=2, main="Bahrain Stock Index",
             col="blue")

# Compute first differences
myData1_diff <- diff(LogDatazoo)
returns <-myData1_diff
View(returns)
#for multiple plots
par("mar")
par(mar=c(2,2,2,2))
par(mfrow=c(3,2))
plot1 <-plot(returns[,1],xlab = "year",ylab ="SPGlobalCleanEnergyIndex",
             type = "l",lwd=2,main="SPGlobal Clean Energy Index",
             col="blue")

plot1 <-plot(returns[,2],xlab = "year",ylab ="Oil Prices",
             type = "l",lwd=2,main="Oil Price",col="blue")
plot1 <-plot(returns[,3],xlab = "year",ylab ="Emission price",
             type = "l",lwd=2, main="Emission price" ,col="blue")

plot1 <-plot(returns[,4],xlab = "year",ylab ="Saudi Energy Index",
             type = "l",lwd=2,main="Saudi Energy Index",col="blue")

plot1 <-plot(returns[,5],xlab = "year",ylab ="UAE Energy Index",
             type = "l",lwd=2,main="UAE Energy Index",col="blue")
plot1 <-plot(returns[,6],xlab = "year",ylab ="Kuwait Energy Index",
             type = "l",lwd=2,main="Kuwait Energy Index",col="blue")
plot1<- plot(returns[,7], xlab = "year", ylab ="Saudi",
             type = "l", lwd=2, main="Saudi Stock  Index",
             col="blue")
plot1<- plot(returns[,8], xlab = "year", ylab ="UAE",
             type = "l", lwd=2, main="Abu Dhabi Stock  Index",
             col="blue")
plot1<- plot(returns[,9], xlab = "year", ylab ="Kuwait",
             type = "l", lwd=2, main="Kuwait Stock Index",
             col="blue")
plot1<- plot(returns[,10], xlab = "year", ylab ="Qatar",
             type = "l", lwd=2, main="Qatar Stock Index",
             col="blue")
plot1<- plot(returns[,11], xlab = "year", ylab ="Oman",
             type = "l", lwd=2, main="Oman Stock Index",
             col="blue")
plot1<- plot(returns[,12], xlab = "year", ylab ="Bahrain",
             type = "l", lwd=2, main="Bahrain Stock Index",
             col="blue")


#Volatility
# Calculate the 5-day moving average for all variables
install.packages("dplyr")
library(dplyr)
DataV1<-returns^2
DataV1 <- as.data.frame(DataV)
DataV1<- DataV1 %>%
  mutate_all(~rollapply(.x, width = 5, FUN = mean, align = "right", fill = NA))
View(DataV1)
DataV1 <- na.omit(DataV1)
DataVzoo <- zoo(as.matrix(DataV1), order.by = as.Date(rownames(DataV1)))
View(DataVzoo)



#plot the 5days moving average#
par("mar")
par(mar=c(2,2,2,2))
par(mfrow=c(3,2))
plot1<- plot(DataVzoo[,1], xlab = "year", ylab ="CE",
             type = "l", lwd=1, main="Global Clean energy ",
             col="red")

plot1<- plot(DataVzoo[,2], xlab = "year", ylab ="OP",
             type = "l", lwd=2, main="Oil price",
             col="red")
plot1<- plot(DataVzoo[,3], xlab = "year", ylab ="EP",
             type = "l", lwd=2, main="CO2 emission price",
             col="red")
plot1<- plot(DataVzoo[,4], xlab = "year", ylab ="SEI",
             type = "l", lwd=2, main="Saudi Energy Stock Index",
             col="red")
plot1<- plot(DataVzoo[,5], xlab = "year", ylab ="UAEI",
             type = "l", lwd=2, main="UAE Energy stock index",
             col="red")
plot1<- plot(DataVzoo[,6], xlab = "year", ylab ="KEI",
             type = "l", lwd=2, main="Kuwait Energy Stock Index",
             col="red")
plot1<- plot(DataVzoo[,7], xlab = "year", ylab ="Saudi",
             type = "l", lwd=2, main="Saudi Stock  Index",
             col="red")
plot1<- plot(DataVzoo[,8], xlab = "year", ylab ="UAE",
             type = "l", lwd=2, main="Abu Dhabi Stock  Index",
             col="red")
plot1<- plot(DataVzoo[,9], xlab = "year", ylab ="Kuwait",
             type = "l", lwd=2, main="Kuwait Stock Index",
             col="red")
plot1<- plot(DataVzoo[,10], xlab = "year", ylab ="Qatar",
             type = "l", lwd=2, main="Qatar Stock Index",
             col="red")
plot1<- plot(DataVzoo[,11], xlab = "year", ylab ="Oman",
             type = "l", lwd=2, main="Oman Stock Index",
             col="red")
plot1<- plot(DataVzoo[,12], xlab = "year", ylab ="Bahrain",
             type = "l", lwd=2, main="Bahrain Stock Index",
             col="red")

View(Countrydata)

#ConnectednessApproach
install.packages("ConnectednessApproach")
library(ConnectednessApproach)
library(zoo)
dca = ConnectednessApproach(Countrydata, 
                            nlag=1, 
                            nfore=10,
                            model="TVP-VAR",
                            connectedness="Time",
                            Connectedness_config=list(TimeConnectedness=list(generalized=TRUE)))
PlotTCI(dca, ylim=c(0,80))
PlotNetwork(dca, method="NPDC")
PlotNetwork(dca, method="PCI")
PlotNET(dca, ylim=c(-100,100))
VD<- dca[["TABLE"]]
View(VD)
VD <- as.data.frame(VD)
library(writexl)
file_path1 <- "C:\\Users\\ml16kaa\\OneDrive - University of Leeds\\Khawlah\\EE\\Data and Results\\Results\\Table2.xlsx"
write_xlsx(list(VD), path = file_path1)

dca1 = ConnectednessApproach(Sectordata, 
                             nlag=1, 
                             nfore=10,
                             model="TVP-VAR",
                             connectedness="Time",
                             Connectedness_config=list(TimeConnectedness=list(generalized=TRUE)))
PlotTCI(dca1, ylim=c(0,80))
PlotNetwork(dca1, method="NPDC")
PlotNetwork(dca1, method="PCI")
PlotNET(dca1, ylim=c(-100,100))
VD1<- dca1[["TABLE"]]
View(VD1)
VD1 <- as.data.frame(VD1)
library(writexl)
file_path1 <- "C:\\Users\\ml16kaa\\OneDrive - University of Leeds\\Khawlah\\EE\\Data and Results\\Results\\Table3.xlsx"
write_xlsx(list(VD1), path = file_path1)

##Volatility using 5days moving average- Connectedness##
CountryDataV<-DataVzoo[,-4]
CountryDataV<-CountryDataV[,-4]
CountryDataV<-CountryDataV[,-4]
View(CountryDataV)
dca1 = ConnectednessApproach(CountryDataV, 
                             nlag=1, 
                             nfore=10,
                             model="TVP-VAR",
                             connectedness="Time",
                             Connectedness_config=list(TimeConnectedness=list(generalized=TRUE)))
PlotTCI(dca1, ylim=c(0,80))
PlotNetwork(dca1, method="NPDC")
PlotNetwork(dca1, method="PCI")
PlotNET(dca1, ylim=c(-100,100))
VD1<- dca1[["TABLE"]]
View(VD1)
VD1 <- as.data.frame(VD1)
library(writexl)
file_path1 <- "C:\\Users\\ml16kaa\\OneDrive - University of Leeds\\Khawlah\\EE\\Data and Results\\Results\\Table8.xlsx"
write_xlsx(list(VD1), path = file_path1)

#volatility connectedness among energy markets and the GCC energy-sector stock markets##
#5days moving average##
library(zoo)
View(DataVzoo)
Sectordata<-DataVzoo[,-7]
View(Sectordata)
Sectordata<-Sectordata[,-7]
Sectordata<-Sectordata[,-7]
Sectordata<-Sectordata[,-7]
Sectordata<-Sectordata[,-7]

dca2 = ConnectednessApproach(Sectordata, 
                             nlag=1, 
                             nfore=10,
                             model="TVP-VAR",
                             connectedness="Time",
                             Connectedness_config=list(TimeConnectedness=list(generalized=TRUE)))
PlotTCI(dca2, ylim=c(0,80))
PlotNetwork(dca2, method="NPDC")
PlotNetwork(dca2, method="PCI")
PlotNET(dca2, ylim=c(-60,60))
VD2<- dca2[["TABLE"]]
View(VD2)
VD2 <- as.data.frame(VD2)
file_path1 <- "C:\\Users\\ml16kaa\\OneDrive - University of Leeds\\Khawlah\\EE\\Data and Results\\Results\\Table9.xlsx"
library(writexl)
write_xlsx(list(VD2), path = file_path1) 

dca3 = ConnectednessApproach(CountryDataV, 
                             nlag=1, 
                             nfore=10,
                             model="TVP-VAR",
                             connectedness="Time",
                             Connectedness_config=list(TimeConnectedness=list(generalized=TRUE)))
PlotTCI(dca3, ylim=c(0,80))
PlotNetwork(dca3, method="NPDC")
PlotNetwork(dca3, method="PCI")
PlotNET(dca3, ylim=c(-60,60))
VD3<- dca3[["TABLE"]]
View(VD3)
VD3 <- as.data.frame(VD3)
file_path1 <- "Data/Model3.xlsx"
library(writexl)
write_xlsx(list(VD3), path = file_path1) 

##Volatility 10days moving average
# Calculate the 10-day moving average for all variables
install.packages("dplyr")
library(dplyr)
DataV2<-returns^2
DataV2 <- as.data.frame(DataV2)
DataV2<- DataV2 %>%
  mutate_all(~rollapply(.x, width = 10, FUN = mean, align = "right", fill = NA))
View(DataV2)
DataV2 <- na.omit(DataV2)
DataVzoo1 <- zoo(as.matrix(DataV2), order.by = as.Date(rownames(DataV2)))
View(DataVzoo1)
CountryDataV1<-DataVzoo1[,-4]
CountryDataV1<-CountryDataV1[,-4]
CountryDataV1<-CountryDataV1[,-4]
View(CountryDataV1)
Sectordata1<-DataVzoo1[,-7]
View(Sectordata1)
Sectordata1<-Sectordata1[,-7]
Sectordata1<-Sectordata1[,-7]
Sectordata1<-Sectordata1[,-7]
Sectordata1<-Sectordata1[,-7]
dca3 = ConnectednessApproach(CountryDataV1, 
                             nlag=1, 
                             nfore=10,
                             model="TVP-VAR",
                             connectedness="Time",
                             Connectedness_config=list(TimeConnectedness=list(generalized=TRUE)))
PlotTCI(dca3, ylim=c(0,80))
PlotNetwork(dca3, method="NPDC")
PlotNetwork(dca3, method="PCI")
PlotNET(dca3, ylim=c(-80,80))
VD3<- dca3[["TABLE"]]
View(VD3)
VD3 <- as.data.frame(VD3)
file_path1 <- "C:\\Users\\ml16kaa\\OneDrive - University of Leeds\\Khawlah\\EE\\Data and Results\\Results\\TableV10.xlsx"
library(writexl)
write_xlsx(list(VD3), path = file_path1) 
dca4 = ConnectednessApproach(Sectordata1, 
                             nlag=1, 
                             nfore=10,
                             model="TVP-VAR",
                             connectedness="Time",
                             Connectedness_config=list(TimeConnectedness=list(generalized=TRUE)))
PlotTCI(dca4, ylim=c(0,80))
PlotNetwork(dca4, method="NPDC")
PlotNetwork(dca4, method="PCI")
PlotNET(dca4, ylim=c(-60,60))
VD4<- dca4[["TABLE"]]
View(VD4)
VD4 <- as.data.frame(VD4)
file_path1 <- "C:\\Users\\ml16kaa\\OneDrive - University of Leeds\\Khawlah\\EE\\Data and Results\\Results\\TableV10S.xlsx"
library(writexl)
write_xlsx(list(VD4), path = file_path1) 
#####plot the 10days Moving average### 
par("mar")
par(mar=c(2,2,2,2))
par(mfrow=c(3,2))
plot1<- plot(DataVzoo1[,1], xlab = "year", ylab ="CE",
             type = "l", lwd=1, main="Global Clean energy ",
             col="red")
plot1<- plot(DataVzoo1[,2], xlab = "year", ylab ="OP",
             type = "l", lwd=2, main="Oil price",
             col="red")
plot1<- plot(DataVzoo1[,3], xlab = "year", ylab ="EP",
             type = "l", lwd=2, main="CO2 emission price",
             col="red")
plot1<- plot(DataVzoo1[,4], xlab = "year", ylab ="SEI",
             type = "l", lwd=2, main="Saudi Energy Stock Index",
             col="red")
plot1<- plot(DataVzoo1[,5], xlab = "year", ylab ="UAEI",
             type = "l", lwd=2, main="UAE Energy stock index",
             col="red")
plot1<- plot(DataVzoo1[,6], xlab = "year", ylab ="KEI",
             type = "l", lwd=2, main="Kuwait Energy Stock Index",
             col="red")
plot1<- plot(DataVzoo1[,7], xlab = "year", ylab ="Saudi",
             type = "l", lwd=2, main="Saudi Stock  Index",
             col="red")
plot1<- plot(DataVzoo1[,8], xlab = "year", ylab ="UAE",
             type = "l", lwd=2, main="Abu Dhabi Stock  Index",
             col="red")
plot1<- plot(DataVzoo1[,9], xlab = "year", ylab ="Kuwait",
             type = "l", lwd=2, main="Kuwait Stock Index",
             col="red")
plot1<- plot(DataVzoo[,10], xlab = "year", ylab ="Qatar",
             type = "l", lwd=2, main="Qatar Stock Index",
             col="red")
plot1<- plot(DataVzoo1[,11], xlab = "year", ylab ="Oman",
             type = "l", lwd=2, main="Oman Stock Index",
             col="red")
plot1<- plot(DataVzoo1[,12], xlab = "year", ylab ="Bahrain",
             type = "l", lwd=2, main="Bahrain Stock Index",
             col="red")
##Volatility 15days moving average
# Calculate the 15-day moving average for all variables
install.packages("dplyr")
library(dplyr)
DataV3<-returns^2
DataV3 <- as.data.frame(DataV3)
DataV3<- DataV3 %>%
  mutate_all(~rollapply(.x, width = 15, FUN = mean, align = "right", fill = NA))
View(DataV3)
DataV3 <- na.omit(DataV3)
DataVzoo2 <- zoo(as.matrix(DataV3), order.by = as.Date(rownames(DataV3)))
View(DataVzoo2)
CountryDataV2<-DataVzoo2[,-4]
CountryDataV2<-CountryDataV2[,-4]
CountryDataV2<-CountryDataV2[,-4]
View(CountryDataV2)
Sectordata2<-DataVzoo2[,-7]
View(Sectordata2)
Sectordata2<-Sectordata2[,-7]
Sectordata2<-Sectordata2[,-7]
Sectordata2<-Sectordata2[,-7]
Sectordata2<-Sectordata2[,-7]
dca4 = ConnectednessApproach(CountryDataV2, 
                             nlag=1, 
                             nfore=10,
                             model="TVP-VAR",
                             connectedness="Time",
                             Connectedness_config=list(TimeConnectedness=list(generalized=TRUE)))
PlotTCI(dca4, ylim=c(0,80))
PlotNetwork(dca4, method="NPDC")
PlotNetwork(dca4, method="PCI")
PlotNET(dca4, ylim=c(-80,80))
VD4<- dca4[["TABLE"]]
View(VD4)
VD4 <- as.data.frame(VD4)
file_path1 <- "C:\\Users\\ml16kaa\\OneDrive - University of Leeds\\Khawlah\\EE\\Data and Results\\Results\\TableV15.xlsx"
library(writexl)
write_xlsx(list(VD4), path = file_path1) 
dca5 = ConnectednessApproach(Sectordata2, 
                             nlag=1, 
                             nfore=10,
                             model="TVP-VAR",
                             connectedness="Time",
                             Connectedness_config=list(TimeConnectedness=list(generalized=TRUE)))
PlotTCI(dca5, ylim=c(0,80))
PlotNetwork(dca5, method="NPDC")
PlotNetwork(dca5, method="PCI")
PlotNET(dca5, ylim=c(-60,60))
VD5<- dca5[["TABLE"]]
View(VD5)
VD5 <- as.data.frame(VD5)
file_path1 <- "C:\\Users\\ml16kaa\\OneDrive - University of Leeds\\Khawlah\\EE\\Data and Results\\Results\\TableV15S.xlsx"
library(writexl)
write_xlsx(list(VD5), path = file_path1) 
library(zoo)
####plot the 15days moving average 
par("mar")
par(mar=c(2,2,2,2))
par(mfrow=c(3,2))
plot1<- plot(DataVzoo2[,1], xlab = "year", ylab ="CE",
             type = "l", lwd=1, main="Global Clean energy ",
             col="red")

plot1<- plot(DataVzoo2[,2], xlab = "year", ylab ="OP",
             type = "l", lwd=2, main="Oil price",
             col="red")
plot1<- plot(DataVzoo2[,3], xlab = "year", ylab ="EP",
             type = "l", lwd=2, main="CO2 emission price",
             col="red")
plot1<- plot(DataVzoo2[,4], xlab = "year", ylab ="SEI",
             type = "l", lwd=2, main="Saudi Energy Stock Index",
             col="red")
plot1<- plot(DataVzoo2[,5], xlab = "year", ylab ="UAEI",
             type = "l", lwd=2, main="UAE Energy stock index",
             col="red")
plot1<- plot(DataVzoo2[,6], xlab = "year", ylab ="KEI",
             type = "l", lwd=2, main="Kuwait Energy Stock Index",
             col="red")
plot1<- plot(DataVzoo2[,7], xlab = "year", ylab ="Saudi",
             type = "l", lwd=2, main="Saudi Stock  Index",
             col="red")
plot1<- plot(DataVzoo2[,8], xlab = "year", ylab ="UAE",
             type = "l", lwd=2, main="Abu Dhabi Stock  Index",
             col="red")
plot1<- plot(DataVzoo2[,9], xlab = "year", ylab ="Kuwait",
             type = "l", lwd=2, main="Kuwait Stock Index",
             col="red")
plot1<- plot(DataVzoo2[,10], xlab = "year", ylab ="Qatar",
             type = "l", lwd=2, main="Qatar Stock Index",
             col="red")
plot1<- plot(DataVzoo2[,11], xlab = "year", ylab ="Oman",
             type = "l", lwd=2, main="Oman Stock Index",
             col="red")
plot1<- plot(DataVzoo2[,12], xlab = "year", ylab ="Bahrain",
             type = "l", lwd=2, main="Bahrain Stock Index",
             col="red")
##Volatility 20days moving average
# Calculate the 20-day moving average for all variables
install.packages("dplyr")
library(dplyr)
library(ConnectednessApproach)
DataV4<-returns^2
DataV4 <- as.data.frame(DataV4)
DataV4<- DataV4 %>%
  mutate_all(~rollapply(.x, width = 20, FUN = mean, align = "right", fill = NA))
View(DataV4)
DataV4 <- na.omit(DataV4)
DataVzoo3 <- zoo(as.matrix(DataV4), order.by = as.Date(rownames(DataV4)))
View(DataVzoo3)
CountryDataV3<-DataVzoo3[,-4]
CountryDataV3<-CountryDataV3[,-4]
CountryDataV3<-CountryDataV3[,-4]
View(CountryDataV3)
Sectordata3<-DataVzoo3[,-7]
View(Sectordata3)
Sectordata3<-Sectordata3[,-7]
Sectordata3<-Sectordata3[,-7]
Sectordata3<-Sectordata3[,-7]
Sectordata3<-Sectordata3[,-7]
Sectordata3<-Sectordata3[,-7]
dca6 = ConnectednessApproach(CountryDataV3, 
                             nlag=1, 
                             nfore=10,
                             model="TVP-VAR",
                             connectedness="Time",
                             Connectedness_config=list(TimeConnectedness=list(generalized=TRUE)))
PlotTCI(dca6, ylim=c(0,80))
PlotNetwork(dca6, method="NPDC")
PlotNetwork(dca6, method="PCI")
PlotNET(dca6, ylim=c(-80,80))
VD6<- dca6[["TABLE"]]
View(VD6)
VD6 <- as.data.frame(VD6)
file_path1 <- "C:\\Users\\ml16kaa\\OneDrive - University of Leeds\\Khawlah\\EE\\Data and Results\\Results\\TableV20.xlsx"
library(writexl)
write_xlsx(list(VD6), path = file_path1) 
dca7 = ConnectednessApproach(Sectordata3, 
                             nlag=1, 
                             nfore=10,
                             model="TVP-VAR",
                             connectedness="Time",
                             Connectedness_config=list(TimeConnectedness=list(generalized=TRUE)))
PlotTCI(dca7, ylim=c(0,80))
PlotNetwork(dca7, method="NPDC")
PlotNetwork(dca7, method="PCI")
PlotNET(dca7, ylim=c(-60,60))
VD7<- dca7[["TABLE"]]
View(VD7)
VD7 <- as.data.frame(VD7)
file_path1 <- "C:\\Users\\ml16kaa\\OneDrive - University of Leeds\\Khawlah\\EE\\Data and Results\\Results\\TableV20S.xlsx"
library(writexl)
write_xlsx(list(VD7), path = file_path1) 
####plot the 20days moning average 
par("mar")
par(mar=c(2,2,2,2))
par(mfrow=c(3,2))
plot1<- plot(DataVzoo3[,1], xlab = "year", ylab ="CE",
             type = "l", lwd=1, main="Global Clean energy ",
             col="red")

plot1<- plot(DataVzoo3[,2], xlab = "year", ylab ="OP",
             type = "l", lwd=2, main="Oil price",
             col="red")
plot1<- plot(DataVzoo3[,3], xlab = "year", ylab ="EP",
             type = "l", lwd=2, main="CO2 emission price",
             col="red")
plot1<- plot(DataVzoo3[,4], xlab = "year", ylab ="SEI",
             type = "l", lwd=2, main="Saudi Energy Stock Index",
             col="red")
plot1<- plot(DataVzoo3[,5], xlab = "year", ylab ="UAEI",
             type = "l", lwd=2, main="UAE Energy stock index",
             col="red")
plot1<- plot(DataVzoo3[,6], xlab = "year", ylab ="KEI",
             type = "l", lwd=2, main="Kuwait Energy Stock Index",
             col="red")
plot1<- plot(DataVzoo3[,7], xlab = "year", ylab ="Saudi",
             type = "l", lwd=2, main="Saudi Stock  Index",
             col="red")
plot1<- plot(DataVzoo3[,8], xlab = "year", ylab ="UAE",
             type = "l", lwd=2, main="Abu Dhabi Stock  Index",
             col="red")
plot1<- plot(DataVzoo3[,9], xlab = "year", ylab ="Kuwait",
             type = "l", lwd=2, main="Kuwait Stock Index",
             col="red")
plot1<- plot(DataVzoo3[,10], xlab = "year", ylab ="Qatar",
             type = "l", lwd=2, main="Qatar Stock Index",
             col="red")
plot1<- plot(DataVzoo3[,11], xlab = "year", ylab ="Oman",
             type = "l", lwd=2, main="Oman Stock Index",
             col="red")
plot1<- plot(DataVzoo3[,12], xlab = "year", ylab ="Bahrain",
             type = "l", lwd=2, main="Bahrain Stock Index",
             col="red")
### combine the different volatility in one plot###
par("mar")
par(mar=c(2,2,2,2))
par(mfrow=c(3,2))
# Plotting for Global Clean energy
plot(DataVzoo[,1], xlab = "Year", ylab ="Global Clean energy", type = "l", lwd=1, main="Global Clean energy", col="red")
lines(DataVzoo1[,1], col="blue")
lines(DataVzoo2[,1], col="green")
lines(DataVzoo3[,1], col="orange")
lines(GARCH[,1], col="black")
# Add legend
legend("topright", legend=c("5-days", "10-days", "15-days", "20-days", "GARCH(1,1)"), col=c("red", "blue", "green", "orange", "black"), lty=1, lwd=2, cex=0.8)

# Plotting for Oil price
plot(DataVzoo[,2], xlab = "Year", ylab ="Oil price", type = "l", lwd=1, main="Oil price", col="red")
lines(DataVzoo1[,2], col="blue")
lines(DataVzoo2[,2], col="green")
lines(DataVzoo3[,2], col="orange")
lines(GARCH[,2], col="black")

# Add legend
legend("topright", legend=c("5-days", "10-days", "15-days", "20-days", "GARCH(1,1)"), col=c("red", "blue", "green", "orange", "black"), lty=1, lwd=2, cex=0.8)

# Plotting for CO2 emission price
plot(DataVzoo[,3], xlab = "Year", ylab ="CO2 emission price", type = "l", lwd=1, main="CO2 emission price", col="red")
lines(DataVzoo1[,3], col="blue")
lines(DataVzoo2[,3], col="green")
lines(DataVzoo3[,3], col="orange")
lines(GARCH[,3], col="black")
# Add legend
legend("topright", legend=c("5-days", "10-days", "15-days", "20-days", "GARCH(1,1)"), col=c("red", "blue", "green", "orange", "black"), lty=1, lwd=2, cex=0.8)

# Plotting for Saudi Energy Stock Index
plot(DataVzoo[,4], xlab = "Year", ylab ="Saudi Energy Stock Index", type = "l", lwd=1, main="Saudi Energy Stock Index", col="red")
lines(DataVzoo1[,4], col="blue")
lines(DataVzoo2[,4], col="green")
lines(DataVzoo3[,4], col="orange")
lines(GARCH[,4], col="black")

# Add legend
legend("topright", legend=c("5-days", "10-days", "15-days", "20-days", "GARCH(1,1)"), col=c("red", "blue", "green", "orange", "black"), lty=1, lwd=2, cex=0.8)

# Plotting for UAE Energy stock index
plot(DataVzoo[,5], xlab = "Year", ylab ="UAE Energy stock index", type = "l", lwd=1, main="UAE Energy stock index", col="red")
lines(DataVzoo1[,5], col="blue")
lines(DataVzoo2[,5], col="green")
lines(DataVzoo3[,5], col="orange")
lines(GARCH[,5], col="black")

# Add legend
legend("topright", legend=c("5-days", "10-days", "15-days", "20-days", "GARCH(1,1)"), col=c("red", "blue", "green", "orange", "black"), lty=1, lwd=2, cex=0.8)

# Plotting for Kuwait Energy Stock Index
plot(DataVzoo[,6], xlab = "Year", ylab ="Kuwait Energy Stock Index", type = "l", lwd=1, main="Kuwait Energy Stock Index", col="red")
lines(DataVzoo1[,6], col="blue")
lines(DataVzoo2[,6], col="green")
lines(DataVzoo3[,6], col="orange")
lines(GARCH[,6], col="black")
# Add legend
legend("topright", legend=c("5-days", "10-days", "15-days", "20-days", "GARCH(1,1)"), col=c("red", "blue", "green", "orange", "black"), lty=1, lwd=2, cex=0.8)

# Plotting for Saudi Stock Index
plot(DataVzoo[,7], xlab="Year", ylab="Saudi Stock Index", type="l", lwd=1, main="Saudi Stock Index", col="red")
lines(DataVzoo1[,7], col="blue")
lines(DataVzoo2[,7], col="green")
lines(DataVzoo3[,7], col="orange")
lines(GARCH[,7], col="black")


# Add legend
legend("topright", legend=c("5-days", "10-days", "15-days", "20-days", "GARCH(1,1)"), col=c("red", "blue", "green", "orange", "black"), lty=1, lwd=2, cex=0.8)

# Plotting for Abu Dhabi Stock Index
plot(DataVzoo[,8], xlab="Year", ylab="Abu Dhabi Stock Index", type="l", lwd=1, main="Abu Dhabi Stock Index", col="red")
lines(DataVzoo1[,8], col="blue")
lines(DataVzoo2[,8], col="green")
lines(DataVzoo3[,8], col="orange")
lines(GARCH[,8], col="black")
# Add legend
legend("topright", legend=c("5-days", "10-days", "15-days", "20-days", "GARCH(1,1)"), col=c("red", "blue", "green", "orange", "black"), lty=1, lwd=2, cex=0.8)

# Plotting for Kuwait Stock Index
plot(DataVzoo[,9], xlab="Year", ylab="Kuwait Stock Index", type="l", lwd=1, main="Kuwait Stock Index", col="red")
lines(DataVzoo1[,9], col="blue")
lines(DataVzoo2[,9], col="green")
lines(DataVzoo3[,9], col="orange")
lines(GARCH[,9], col="black")
# Add legend
legend("topright", legend=c("5-days", "10-days", "15-days", "20-days", "GARCH(1,1)"), col=c("red", "blue", "green", "orange", "black"), lty=1, lwd=2, cex=0.8)

# Plotting for Qatar Stock Index
plot(DataVzoo[,10], xlab="Year", ylab="Qatar Stock Index", type="l", lwd=1, main="Qatar Stock Index", col="red")
lines(DataVzoo1[,10], col="blue")
lines(DataVzoo2[,10], col="green")
lines(DataVzoo3[,10], col="orange")
lines(GARCH[,10], col="black")
# Add legend
legend("topright", legend=c("5-days", "10-days", "15-days", "20-days", "GARCH(1,1)"), col=c("red", "blue", "green", "orange", "black"), lty=1, lwd=2, cex=0.8)

# Plotting for Oman Stock Index
plot(DataVzoo[,11], xlab="Year", ylab="Oman Stock Index", type="l", lwd=1, main="Oman Stock Index", col="red")
lines(DataVzoo1[,11], col="blue")
lines(DataVzoo2[,11], col="green")
lines(DataVzoo3[,11], col="orange")
lines(GARCH[,11], col="black")
# Add legend
legend("topright", legend=c("5-days", "10-days", "15-days", "20-days", "GARCH(1,1)"), col=c("red", "blue", "green", "orange", "black"), lty=1, lwd=2, cex=0.8)

# Plotting for Bahrain Stock Index
plot(DataVzoo[,12], xlab="Year", ylab="Bahrain Stock Index", type="l", lwd=1, main="Bahrain Stock Index", col="red")
lines(DataVzoo1[,12], col="blue")
lines(DataVzoo2[,12], col="green")
lines(DataVzoo3[,12], col="orange")
lines(GARCH[,12], col="black")
# Add legend
legend("topright", legend=c("5-days", "10-days", "15-days", "20-days", "GARCH(1,1)"), col=c("red", "blue", "green", "orange", "black"), lty=1, lwd=2, cex=0.8)


###### Covid-19 sub-sample 

# Define the date range to remove
start_date <- as.Date("2016-01-11")
end_date <- as.Date("2020-03-10")

# Create a condition to keep rows outside the specified date range
condition <- !(index(CountryDataV3) >= start_date & index(CountryDataV3) <= end_date)
# Subset the "zoo" object to remove rows within the date range
CovidSectorV <- CountryDataV3[condition, ]
View(CovidSectorV)
***********
start_date <- as.Date("2022-02-18")
end_date <- as.Date("2023-09-12")

# Create a condition to keep rows outside the specified date range
condition <- !(index(CovidSectorV) >= start_date & index(CovidSectorV) <= end_date)


# Subset the "zoo" object to remove rows within the date range
CovidSectorV <- CovidSectorV[condition, ]


##################### Russia sub-sample 
start_date <- as.Date("2016-01-11")
end_date <- as.Date("2022-02-23")

# Create a condition to keep rows outside the specified date range
condition <- !(index(CountryDataV3) >= start_date & index(CountryDataV3) <= end_date)
# Subset the "zoo" object to remove rows within the date range
RussiaSectorV <- CountryDataV3[condition, ]
View(RussiaSectorV)


############################################Sub-sample results#########
dca7 = ConnectednessApproach(CovidSectorV,
                             
                             nlag=1,
                             
                             nfore=10,
                             
                             model="TVP-VAR",
                             
                             connectedness="Time",
                             
                             Connectedness_config=list(TimeConnectedness=list(generalized=TRUE)))

PlotTCI(dca7, ylim=c(0,100))

PlotNetwork(dca7, method="NPDC")

PlotNetwork(dca7, method="PCI")

PlotNET(dca7, ylim=c(-150,150))

VD7<- dca7[["TABLE"]]

View(VD7)

VD7 <- as.data.frame(VD7)

file_path1 <- "Data/Model6.xlsx"

library(writexl)

write_xlsx(list(VD6), path = file_path1)

dca7 = ConnectednessApproach(CovidallV,
                             
                             nlag=1,
                             
                             nfore=10,
                             
                             model="TVP-VAR",
                             
                             connectedness="Time",
                             
                             Connectedness_config=list(TimeConnectedness=list(generalized=TRUE)))

PlotTCI(dca7, ylim=c(0,100))

PlotNetwork(dca7, method="NPDC")

PlotNetwork(dca7, method="PCI")

PlotNET(dca7, ylim=c(-150,150))

VD7<- dca7[["TABLE"]]

View(VD7)

VD7 <- as.data.frame(VD7)

file_path1 <- "C:\\Users\\ml16kaa\\OneDrive - University of Leeds\\Khawlah\\EE\\Data and Results\\Results\\TableVCOvid20.xlsx"

library(writexl)

write_xlsx(list(VD7), path = file_path1)



dca8 = ConnectednessApproach(RussiaSectorV,
                             
                             nlag=1,
                             
                             nfore=10,
                             
                             model="TVP-VAR",
                             
                             connectedness="Time",
                             
                             Connectedness_config=list(TimeConnectedness=list(generalized=TRUE)))

PlotTCI(dca8, ylim=c(0,100))
PlotNetwork(dca8, method="NPDC")

PlotNetwork(dca8, method="PCI")

PlotNET(dca8, ylim=c(-150,150))



VD8<- dca8[["TABLE"]]

View(VD8)

VD8 <- as.data.frame(VD8)

file_path1 <- "C:\\Users\\ml16kaa\\OneDrive - University of Leeds\\Khawlah\\EE\\Data and Results\\Results\\TableVRussia20.xlsx"

library(writexl)

write_xlsx(list(VD8), path = file_path1)

#### Sub-samples of GARCH volatility 
#Covid-19 sub-sample
start_date <- as.Date("2020-03-11")
end_date <- as.Date("2022-02-18")

# Create a condition to keep rows starting from the specified date
condition <- index_date >= start_date & index_date <= end_date

# Subset the "zoo" object to keep rows starting from the specified date
CovidcountryG <- GARCHc[condition, ]

# View the filtered data
View(CovidcountryG)

# Subset the "zoo" object to remove rows within the date range
CovidcountryG <- zoo(CovidcountryG, order.by = index(CovidcountryG))
## Sector sub-sample 
start_date <- as.Date("2020-03-11")
end_date <- as.Date("2022-02-18")

# Create a condition to keep rows starting from the specified date
condition <- index_date >= start_date & index_date <= end_date

# Subset the "zoo" object to keep rows starting from the specified date
CovidSectorG <- GARCHs[condition, ]

# View the filtered data
View(CovidSectorG)

# Subset the "zoo" object to remove rows within the date range
CovidSectorG <- zoo(CovidSectorG, order.by = index(CovidSectorG))

##################### Russia sub-sample 
# Set the start date to 2022-02-24
start_date <- as.Date("2022-02-24")

# Create a condition to keep rows starting from the specified date
condition <- index_date >= start_date

# Subset the "zoo" object to keep rows starting from the specified date
RussiaCountryG <- GARCHc[condition]

# View the filtered data
View(RussiaCountryG)

# Subset the "zoo" object to remove rows within the date range
RussiaCountryG <- GARCHc[condition, ]
View(RussiaCountryG)
RussiaCountryG <- zoo(RussiaCountryG, order.by = index(RussiaCountryG))

dca9 = ConnectednessApproach(RussiaCountryG,
                             
                             nlag=1,
                             
                             nfore=10,
                             
                             model="TVP-VAR",
                             
                             connectedness="Time",
                             
                             Connectedness_config=list(TimeConnectedness=list(generalized=TRUE)))

PlotTCI(dca9, ylim=c(0,100))
PlotNetwork(dca9, method="NPDC")

PlotNetwork(dca9, method="PCI")

PlotNET(dca9, ylim=c(-150,150))



VD9<- dca9[["TABLE"]]

View(VD9)

VD9 <- as.data.frame(VD9)

file_path1 <- "C:\\Users\\ml16kaa\\OneDrive - University of Leeds\\Khawlah\\EE\\Data and Results\\Results\\TableVRussiaGARCH.xlsx"

library(writexl)

write_xlsx(list(VD9), path = file_path1)
## Sector sub sample 
# Convert index of GARCHc to Date class
index_date <- as.Date(index(GARCHs))

# Set the start date to 2022-02-24
start_date <- as.Date("2022-02-24")

# Create a condition to keep rows starting from the specified date
condition <- index_date >= start_date

# Subset the "zoo" object to keep rows starting from the specified date
RussiaSectorG <- GARCHs[condition]

# Convert RussiaSectorG to zoo object
RussiaSectorG <- zoo(RussiaSectorG, order.by = index(RussiaSectorG))

# View the filtered data
View(RussiaSectorG)

dca10 = ConnectednessApproach(RussiaSectorG,
                              
                              nlag=1,
                              
                              nfore=10,
                              
                              model="TVP-VAR",
                              
                              connectedness="Time",
                              
                              Connectedness_config=list(TimeConnectedness=list(generalized=TRUE)))

PlotTCI(dca10, ylim=c(0,100))
PlotNetwork(dca10, method="NPDC")

PlotNetwork(dca10, method="PCI")

PlotNET(dca10, ylim=c(-150,150))



VD10<- dca10[["TABLE"]]

View(VD10)

VD10 <- as.data.frame(VD10)

file_path1 <- "C:\\Users\\ml16kaa\\OneDrive - University of Leeds\\Khawlah\\EE\\Data and Results\\Results\\TableVRussiaGARCHs.xlsx"

library(writexl)

write_xlsx(list(VD10), path = file_path1)

dca11 = ConnectednessApproach(CovidcountryG,
                              
                              nlag=1,
                              
                              nfore=10,
                              
                              model="TVP-VAR",
                              
                              connectedness="Time",
                              
                              Connectedness_config=list(TimeConnectedness=list(generalized=TRUE)))

PlotTCI(dca11, ylim=c(0,100))
PlotNetwork(dca11, method="NPDC")

PlotNetwork(dca11, method="PCI")

PlotNET(dca11, ylim=c(-150,150))



VD11<- dca11[["TABLE"]]

View(VD11)

VD11 <- as.data.frame(VD11)

file_path1 <- "C:\\Users\\ml16kaa\\OneDrive - University of Leeds\\Khawlah\\EE\\Data and Results\\Results\\TableVcovidGARCH.xlsx"

library(writexl)

write_xlsx(list(VD11), path = file_path1)

dca12 = ConnectednessApproach(CovidSectorG,
                              
                              nlag=1,
                              
                              nfore=10,
                              
                              model="TVP-VAR",
                              
                              connectedness="Time",
                              
                              Connectedness_config=list(TimeConnectedness=list(generalized=TRUE)))

PlotTCI(dca12, ylim=c(0,100))
PlotNetwork(dca12, method="NPDC")

PlotNetwork(dca12, method="PCI")

PlotNET(dca12, ylim=c(-150,150))



VD12<- dca12[["TABLE"]]

View(VD12)

VD12 <- as.data.frame(VD12)

file_path1 <- "C:\\Users\\ml16kaa\\OneDrive - University of Leeds\\Khawlah\\EE\\Data and Results\\Results\\TableVcovidGARCHs.xlsx"

library(writexl)

write_xlsx(list(VD12), path = file_path1)
##Volatility 5-days moving average- Sub-samples Connectedness##
#Covid-19 sub-sample
start_date <- as.Date("2020-03-11")
end_date <- as.Date("2022-02-18")

# Create a condition to keep rows starting from the specified date
condition <- index_date >= start_date & index_date <= end_date

# Subset the "zoo" object to keep rows starting from the specified date
Covidcountry5MA <- CountryDataV[condition, ]

# View the filtered data
View(Covidcountry5MA)

# Subset the "zoo" object to remove rows within the date range
Covidcountry5MA <- zoo(Covidcountry5MA, order.by = index(Covidcountry5MA))
## Sector sub-sample 
start_date <- as.Date("2020-03-11")
end_date <- as.Date("2022-02-18")

# Create a condition to keep rows starting from the specified date
condition <- index_date >= start_date & index_date <= end_date

# Subset the "zoo" object to keep rows starting from the specified date
Covidsector5Ma <- Sectordata[condition, ]

# View the filtered data
View(Covidsector5Ma)

# Subset the "zoo" object to remove rows within the date range
Covidsector5Ma <- zoo(Covidsector5Ma, order.by = index(Covidsector5Ma))

##################### Russia sub-sample 
# Set the start date to 2022-02-24
start_date <- as.Date("2022-02-24")

# Create a condition to keep rows starting from the specified date
condition <- index_date >= start_date

# Subset the "zoo" object to keep rows starting from the specified date
RussiaCountry5Ma <- CountryDataV[condition]
Russiasector5Ma <- Sectordata[condition]
# View the filtered data
View(RussiaCountry5Ma)
RussiaCountry5Ma <- zoo(RussiaCountry5Ma, order.by = index(RussiaCountry5Ma))
Russiasector5Ma<- zoo(Russiasector5Ma, order.by = index(Russiasector5Ma))

dca13 = ConnectednessApproach(RussiaCountry5Ma,
                              
                              nlag=1,
                              
                              nfore=10,
                              
                              model="TVP-VAR",
                              
                              connectedness="Time",
                              
                              Connectedness_config=list(TimeConnectedness=list(generalized=TRUE)))

PlotTCI(dca13, ylim=c(0,100))
PlotNetwork(dca13, method="NPDC")

PlotNetwork(dca13, method="PCI")

PlotNET(dca13, ylim=c(-150,150))



VD13<- dca13[["TABLE"]]

View(VD13)

VD13 <- as.data.frame(VD13)

file_path1 <- "C:\\Users\\ml16kaa\\OneDrive - University of Leeds\\Khawlah\\EE\\Data and Results\\Results\\RussiaCountry5Ma.xlsx"

library(writexl)

write_xlsx(list(VD13), path = file_path1)

dca14 = ConnectednessApproach(Russiasector5Ma,
                              
                              nlag=1,
                              
                              nfore=10,
                              
                              model="TVP-VAR",
                              
                              connectedness="Time",
                              
                              Connectedness_config=list(TimeConnectedness=list(generalized=TRUE)))

PlotTCI(dca14, ylim=c(0,100))
PlotNetwork(dca14, method="NPDC")

PlotNetwork(dca14, method="PCI")

PlotNET(dca14, ylim=c(-150,150))



VD14<- dca14[["TABLE"]]

View(VD14)

VD14 <- as.data.frame(VD14)

file_path1 <- "C:\\Users\\ml16kaa\\OneDrive - University of Leeds\\Khawlah\\EE\\Data and Results\\Results\\Russiasector5Ma.xlsx"

library(writexl)

write_xlsx(list(VD14), path = file_path1)
# Covid-19 subsample using the 5 days moving average##

dca15 = ConnectednessApproach(Covidcountry5MA,
                              
                              nlag=1,
                              
                              nfore=10,
                              
                              model="TVP-VAR",
                              
                              connectedness="Time",
                              
                              Connectedness_config=list(TimeConnectedness=list(generalized=TRUE)))

PlotTCI(dca15, ylim=c(0,100))
PlotNetwork(dca15, method="NPDC")

PlotNetwork(dca15, method="PCI")

PlotNET(dca15, ylim=c(-150,150))



VD15<- dca15[["TABLE"]]

View(VD15)

VD15 <- as.data.frame(VD15)

file_path1 <- "C:\\Users\\ml16kaa\\OneDrive - University of Leeds\\Khawlah\\EE\\Data and Results\\Results\\Covidcountry5MA.xlsx"

library(writexl)

write_xlsx(list(VD15), path = file_path1)

dca16 = ConnectednessApproach(Covidsector5Ma,
                              
                              nlag=1,
                              
                              nfore=10,
                              
                              model="TVP-VAR",
                              
                              connectedness="Time",
                              
                              Connectedness_config=list(TimeConnectedness=list(generalized=TRUE)))

PlotTCI(dca16, ylim=c(0,100))
PlotNetwork(dca16, method="NPDC")

PlotNetwork(dca16, method="PCI")

PlotNET(dca16, ylim=c(-150,150))



VD16<- dca16[["TABLE"]]

View(VD16)

VD16 <- as.data.frame(VD16)

file_path1 <- "C:\\Users\\ml16kaa\\OneDrive - University of Leeds\\Khawlah\\EE\\Data and Results\\Results\\Covidsector5Ma.xlsx"

library(writexl)

write_xlsx(list(VD16), path = file_path1)

##Volatility 20-days moving average- Sub-samples Connectedness##
#Covid-19 sub-sample
start_date <- as.Date("2020-03-11")
end_date <- as.Date("2022-02-18")

# Create a condition to keep rows starting from the specified date
condition <- index_date >= start_date & index_date <= end_date

# Subset the "zoo" object to keep rows starting from the specified date
Covidcountry20MA <- CountryDataV3[condition, ]

# View the filtered data
View(Covidsector20Ma)

# Subset the "zoo" object to remove rows within the date range
Covidcountry20MA <- zoo(Covidcountry20MA, order.by = index(Covidcountry20MA))
## Sector sub-sample 
start_date <- as.Date("2020-03-11")
end_date <- as.Date("2022-02-18")

# Create a condition to keep rows starting from the specified date
condition <- index_date >= start_date & index_date <= end_date

# Subset the "zoo" object to keep rows starting from the specified date
Covidsector20Ma <- Sectordata3[condition, ]

# View the filtered data
View(Covidsector20Ma)

# Subset the "zoo" object to remove rows within the date range
Covidsector20Ma <- zoo(Covidsector20Ma, order.by = index(Covidsector20Ma))

dca16 = ConnectednessApproach(Russiasector20Ma,
                              
                              nlag=1,
                              
                              nfore=10,
                              
                              model="TVP-VAR",
                              
                              connectedness="Time",
                              
                              Connectedness_config=list(TimeConnectedness=list(generalized=TRUE)))

PlotTCI(dca16, ylim=c(0,100))
PlotNetwork(dca16, method="NPDC")

PlotNetwork(dca16, method="PCI")

PlotNET(dca16, ylim=c(-150,150))



VD16<- dca16[["TABLE"]]

View(VD16)

VD16 <- as.data.frame(VD16)

file_path1 <- "C:\\Users\\ml16kaa\\OneDrive - University of Leeds\\Khawlah\\EE\\Data and Results\\Results\\Russiasector20Ma.xlsx"

library(writexl)

write_xlsx(list(VD16), path = file_path1)


##################### Russia sub-sample 
# Set the start date to 2022-02-24
start_date <- as.Date("2022-02-24")

# Create a condition to keep rows starting from the specified date
condition <- index_date >= start_date

# Subset the "zoo" object to keep rows starting from the specified date
RussiaCountry20Ma <- CountryDataV3[condition]
Russiasector20Ma <- Sectordata3[condition]
# View the filtered data
View(RussiaCountry20Ma)
RussiaCountry20Ma <- zoo(RussiaCountry20Ma, order.by = index(RussiaCountry20Ma))
Russiasector20Ma<- zoo(Russiasector20Ma, order.by = index(Russiasector20Ma))
##################################

dca6TCI<- dca6$TCI
View(dca6TCI)
dca7TCI<- dca7$TCI

dca8TCI<- dca8$TCI
dca9TCI<- dca9$TCI
dca1TCI1<-cbind(dca6TCI, dca7TCI)
dca2TCI1<-cbind(dca9TCI, dca8TCI)

dcadca1TCI1 <- as.data.frame(dca1TCI1)
dcadca2TCI1 <- as.data.frame(dca2TCI1)
dcadca1TCI1<- zoo(dcadca1TCI1)
dcadca1TCI1_zoo <- zoo(dcadca1TCI1, as.Date(row.names(dcadca1TCI1)))
dcadca2TCI1_zoo <- zoo(dcadca2TCI1, as.Date(row.names(dcadca2TCI1)))
view(dcadca2TCI1_zoo)
D <- dca1TCI1[[1]]
view(M)
M <- dca1TCI1[1:719,]
Covidzoo <- zoo(M, order.by = D)
View(dca1TCI1)
dca1TCI1$Year <- as.Date(index(dca1TCI1))
date_column <- as.character(index(dca1TCI1))

# Add the date column to your zoo data
dca1TCI1$Year <- date_column
par("mar")

par(mar=c(2,2,2,2))

par(mfrow=c(2,1))

par("mar")

par(mar=c(2,2,2,2))

par(mfrow=c(1,2))
par(mfrow=c(1,1))
plot(dca1TCI1, ylim=c(0,100))
View(dca6)
plot(dcadca1TCI1_zoo[,2], xlab = "rows", ylab = "GCC Energy Sector",
     
     type = "l", lwd = 2, main = "Covid-19 Pandemic",
     
     col = "blue", ylim=c(0,100))
lines(dcadca1TCI1_zoo[,1], col = "red")
legend("topright", legend = c("ALL Share Indices", "Energy Sector Indices"), 
       
       col = c("blue", "red"), lty = 1, lwd = 1, cex = 0.9)
#############
view(dcadca2TCI1_zoo)
plot(dcadca2TCI1_zoo[,2], xlab = "rows", ylab = "GCC Energy Sector",
     
     type = "l", lwd = 2, main = "Russia-Ukraine war",
     
     col = "blue", ylim=c(0,100))
lines(dcadca2TCI1_zoo[,1], col = "red")
legend("topright", legend = c("ALL Share Indices", "Energy Sector Indices"), 
       
       col = c("blue", "red"), lty = 1, lwd = 1, cex = 0.9)




plot(dca8TCI[,1],  main = "Russia-Ukraine war",
     
     col = "blue", ylim=c(0,100))
plot(dcadca1TCI1_zoo [,1], xlab = "rows", ylab = "GCC Energy Sector",
     
     type = "l", lwd = 2, main = "Covid-19 pandemic",
     
     col = "blue")
lines(dcadca1TCI1_zoo[,2], col = "red")






lines(dcadca1TCI1[,2], col = "red")  # Saudi
legend("topright", legend = c("ALL Share Indices", "Energy Sector Indices"), 
       
       col = c("red", "blue" ), lty = 1, lwd = 1, cex = 0.9)


plot(dca1TCI1[,1], xlab = ".",ylab = ".",
     
     ylim = c(0, 90), type = "l",
     
     lwd = 2, main = "Sensitivity of the total return spillover index to the VAR lag structure", col = "blue", cex.main = 0.8)

points(dca1TCI1[, 2], col = "green")

points(dca4TCI1[, 3], col = "orange")

legend("topright", legend = c("Lag order 1", "Lag order 2", "Lag order 3"),
       
       col = c("blue", "green", "orange"), lty = 1, lwd = 1, cex = 0.6)





dca11 = ConnectednessApproach(realized_volatility2,
                              
                              nlag=1,
                              
                              nfore=10,
                              
                              model="TVP-VAR",
                              
                              connectedness="Time",
                              
                              Connectedness_config=list(TimeConnectedness=list(generalized=TRUE)))

PlotTCI(dca9, ylim=c(0,100))



VD11<- dca11[["TABLE"]]

View(VD11)

VD9 <- as.data.frame(VD9)

file_path1 <- "Data/Model9.xlsx"

library(writexl)

write_xlsx(list(VD9), path = file_path1)

----------------------
  
  dca12 = ConnectednessApproach(realized_volatility2,
                                
                                nlag=1,
                                
                                nfore=10,
                                
                                model="TVP-VAR",
                                
                                connectedness="Time",
                                
                                Connectedness_config=list(TimeConnectedness=list(generalized=TRUE)))

PlotTCI(dca11, ylim=c(0,100))

library(ConnectednessApproach)

VD11<- dca11[["TABLE"]]

View(VD11)

VD9 <- as.data.frame(VD9)

file_path1 <- "Data/Model9.xlsx"

library(writexl)

write_xlsx(list(VD9), path = file_path1)


