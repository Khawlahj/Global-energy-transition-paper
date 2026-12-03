####GARCH###
View(returns)
library(zoo)

##CE##
C<-returns[,-c(2:12)]
C<-as.data.frame(C)
View(C)
library(rugarch)
garch_spec <- ugarchspec(variance.model = list(model = "sGARCH", garchOrder = c(1, 1)),
                         mean.model = list(armaOrder = c(1, 0), include.mean = FALSE))
garch_fit <- ugarchfit(spec = garch_spec, data = C)
print(garch_fit)

conditional_volatility1 <- sigma(garch_fit)
View(conditional_volatility1)
plot2<- plot(conditional_volatility1, xlab = "year", ylab ="CE",
             type = "l", lwd=1, main="Global Clean energy ",
             col="red")

plot2
#oil price 
O<-returns[,-c(3:12)]
O<-O[,-1]
O<-as.data.frame(O)
View(O)

library(rugarch)
garch_spec <- ugarchspec(variance.model = list(model = "sGARCH", garchOrder = c(1, 1)),
                         mean.model = list(armaOrder = c(1, 0), include.mean = FALSE))
garch_fit2 <- ugarchfit(spec = garch_spec, data = O)
print(garch_fit2)
conditional_volatility2 <- sigma(garch_fit2)
View(conditional_volatility2)
plot3<- plot(conditional_volatility2, xlab = "year", ylab ="CE",
             type = "l", lwd=1, main="oil price",
             col="red")

plot3
#CO2 emissions
E<-returns[,-c(4:12)]
E<-E[,-c(1:2)]
E<-as.data.frame(E)
View(E)

garch_spec <- ugarchspec(variance.model = list(model = "sGARCH", garchOrder = c(1, 1)),
                         mean.model = list(armaOrder = c(1, 0), include.mean = FALSE))
garch_fit3 <- ugarchfit(spec = garch_spec, data = E)
print(garch_fit3)
conditional_volatility3 <- sigma(garch_fit3)
View(conditional_volatility3)
plot3<- plot(conditional_volatility3, xlab = "year", ylab ="CE",
             type = "l", lwd=1, main="CO2 Emissions price",
             col="red")

plot3
###Saudi Energy##
SE<-returns[,-c(5:12)]
SE<-SE[,-c(1:3)]
SE<-as.data.frame(SE)
View(SE)

garch_spec <- ugarchspec(variance.model = list(model = "sGARCH", garchOrder = c(1, 1)),
                         mean.model = list(armaOrder = c(1, 0), include.mean = FALSE))
garch_fit4<- ugarchfit(spec = garch_spec, data = SE)
print(garch_fit4)
conditional_volatility4 <- sigma(garch_fit4)
View(conditional_volatility4)
plot3<- plot(conditional_volatility4, xlab = "year", ylab ="CE",
             type = "l", lwd=1, main="CO2 Emissions price",
             col="red")

plot3
#UAE Energy##
UE<-returns[,-c(6:12)]
UE<-UE[,-c(1:4)]
UE<-as.data.frame(UE)
View(UE)

garch_spec <- ugarchspec(variance.model = list(model = "sGARCH", garchOrder = c(1, 1)),
                         mean.model = list(armaOrder = c(1, 0), include.mean = FALSE))
garch_fit5 <- ugarchfit(spec = garch_spec, data = UE)
print(garch_fit5)
conditional_volatility5 <- sigma(garch_fit5)
View(conditional_volatility5)
plot3<- plot(conditional_volatility5, xlab = "year", ylab ="CE",
             type = "l", lwd=1, main="CO2 Emissions price",
             col="red")

plot3
##Kuwait Energy##

KE<-returns[,-c(7:12)]
KE<-KE[,-c(1:5)]
KE<-as.data.frame(KE)
View(KE)
library(rugarch)
garch_spec <- ugarchspec(variance.model = list(model = "sGARCH", garchOrder = c(1, 1)),
                         mean.model = list(armaOrder = c(1, 0), include.mean = FALSE))
garch_fit6 <- ugarchfit(spec = garch_spec, data = KE)
print(garch_fit6)
conditional_volatility6 <- sigma(garch_fit6)
View(conditional_volatility6)
plot3<- plot(conditional_volatility6, xlab = "year", ylab ="CE",
             type = "l", lwd=1, main="CO2 Emissions price",
             col="red")

plot3
##Saudi ##
S<-returns[,-c(8:12)]
S<-S[,-c(1:6)]
S<-as.data.frame(S)
View(S)
library(rugarch)
garch_spec <- ugarchspec(variance.model = list(model = "sGARCH", garchOrder = c(1, 1)),
                         mean.model = list(armaOrder = c(1, 0), include.mean = FALSE))
garch_fit7 <- ugarchfit(spec = garch_spec, data = S)
print(garch_fit7)
conditional_volatility7 <- sigma(garch_fit7)
View(conditional_volatility7)

##UAE 
U<-returns[,-c(9:12)]
U<-U[,-c(1:7)]
U<-as.data.frame(U)
View(U)
garch_spec <- ugarchspec(variance.model = list(model = "sGARCH", garchOrder = c(1, 1)),
                         mean.model = list(armaOrder = c(1, 0), include.mean = FALSE))
garch_fit8 <- ugarchfit(spec = garch_spec, data = U)
print(garch_fit8)
conditional_volatility8 <- sigma(garch_fit8)
View(conditional_volatility8)

###Kuwait###
K<-returns[,-c(10:12)]
K<-K[,-c(1:8)]
K<-as.data.frame(K)
View(K)
library(rugarch)
garch_spec <- ugarchspec(variance.model = list(model = "sGARCH", garchOrder = c(1, 1)),
                         mean.model = list(armaOrder = c(1, 0), include.mean = FALSE))
garch_fit9 <- ugarchfit(spec = garch_spec, data = K)
print(garch_fit9)
conditional_volatility9 <- sigma(garch_fit9)
View(conditional_volatility9)
##Qatar###
Q<-returns[,-c(11:12)]
Q<-Q[,-c(1:9)]
Q<-as.data.frame(Q)
View(Q)
library(rugarch)
garch_spec <- ugarchspec(variance.model = list(model = "sGARCH", garchOrder = c(1, 1)),
                         mean.model = list(armaOrder = c(1, 0), include.mean = FALSE))
garch_fit10 <- ugarchfit(spec = garch_spec, data = Q)
print(garch_fit10)
conditional_volatility10 <- sigma(garch_fit10)
View(conditional_volatility10)
#Oman##
M<-returns[,-12]
M<-M[,-c(1:10)]
M<-as.data.frame(M)
View(M)
garch_spec <- ugarchspec(variance.model = list(model = "sGARCH", garchOrder = c(1, 1)),
                         mean.model = list(armaOrder = c(1, 0), include.mean = FALSE))
garch_fit11 <- ugarchfit(spec = garch_spec, data = M)
print(garch_fit11)
conditional_volatility11 <- sigma(garch_fit11)
View(conditional_volatility11)
#Bahrain##

B<-returns[,-c(1:11)]
B<-as.data.frame(B)
View(B)
library(rugarch)
garch_spec <- ugarchspec(variance.model = list(model = "sGARCH", garchOrder = c(1, 1)),
                         mean.model = list(armaOrder = c(1, 0), include.mean = FALSE))
garch_fit12 <- ugarchfit(spec = garch_spec, data = B)
print(garch_fit12)
conditional_volatility12 <- sigma(garch_fit12)
View(conditional_volatility12)


combined_data <- cbind(conditional_volatility1, conditional_volatility2,
                       conditional_volatility3,conditional_volatility4,
                       conditional_volatility5,conditional_volatility6,
                       conditional_volatility7,conditional_volatility8,
                       conditional_volatility9,conditional_volatility10,
                       conditional_volatility11,conditional_volatility12)
View(combined_data)
colnames(combined_data) <- c("CE", "OP", "EP", "SaudiEnergy", "UAEEnergy", "KuwaitEnergy",
                             "Saudi", "UAE", "Kuwait", "Qatar", "Oman", "Bahrain")

saveRDS(combined_data, file = "GARCH.Rds")
GARCH<-combined_data
GARCH <- as.zoo(combined_data)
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





par("mar")
par(mar=c(2,2,2,2))
par(mfrow=c(3,2))
plot1<-plot(GARCH[,1], xlab = "year", ylab ="CE",
            type = "l", lwd=1, main="Global Clean energy ",
            col="red")
plot1<-plot(GARCH[,2], xlab = "year", ylab ="OP",
            type = "l", lwd=2, main="Oil price",
            col="red")
plot1<- plot(GARCH[,3], xlab = "year", ylab ="EP",
             type = "l", lwd=2, main="CO2 emission price",
             col="red")
plot1<- plot(GARCH[,4], xlab = "year", ylab ="SEI",
             type = "l", lwd=2, main="Saudi Energy Stock Index",
             col="red")
plot1<- plot(GARCH[,5], xlab = "year", ylab ="UAEI",
             type = "l", lwd=2, main="UAE Energy stock index",
             col="red")
plot1<- plot(GARCH[,6], xlab = "year", ylab ="KEI",
             type = "l", lwd=2, main="Kuwait Energy Stock Index",
             col="red")

plot1<- plot(GARCH[,7], xlab = "year", ylab ="Saudi",
             type = "l", lwd=2, main="Saudi Stock  Index",
             col="red")
plot1<- plot(GARCH[,8], xlab = "year", ylab ="UAE",
             type = "l", lwd=2, main="Abu Dhabi Stock  Index",
             col="red")
plot1<- plot(GARCH[,9], xlab = "year", ylab ="Kuwait",
             type = "l", lwd=2, main="Kuwait Stock Index",
             col="red")
plot1<- plot(GARCH[,10], xlab = "year", ylab ="Qatar",
             type = "l", lwd=2, main="Qatar Stock Index",
             col="red")
plot1<- plot(GARCH[,11], xlab = "year", ylab ="Oman",
             type = "l", lwd=2, main="Oman Stock Index",
             col="red")
plot1<- plot(GARCH[,12], xlab = "year", ylab ="Bahrain",
             type = "l", lwd=2, main="Bahrain Stock Index",
             col="red")