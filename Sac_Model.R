#imports
library('hydromad')
library('zoo')
library('ggplot2')

setwd("C:/Users/Delanie Williams/OneDrive - The University of Alabama/Research/Thesis Materials/Datasets/Forcings")

#reading in file
#top
dataset <-read.csv("T1_1055657_forcing.csv")
#bottom
#dataset <- read.csv("B1_1076281_forcing.csv")

#pre-processing
names(dataset) <- c('NA1','Datetime','P','T','Q','PET')
dataset$P[dataset$P < 0] <-NA
dataset$Q[dataset$Q < 0] <-NA
dataset$PET[dataset$PET < 0] <- NA
#dataset[['Datetime']] <- as.Date(dataset[['Datetime']], format="%d/%m/%Y")
print(names(dataset))
print(dataset)

#switching to correct format
P <- zoo(dataset[,3] ,as.Date(dataset$Datetime))
head(index(P))
class(index(P))
range(index(P))
E <- zoo(dataset[,6] ,as.Date(dataset$Datetime))
Q <- zoo(dataset[,5] ,as.Date(dataset$Datetime))
summary(Q)
partial=merge(P,E, all=TRUE)
complete=merge(partial, Q, all=TRUE)
head(complete)
range(time(complete))
complete <- na.trim(complete)
head(complete)

#Fitting model
cal <- window(complete, start="1996-01-01", end ="1998-12-31")
val <- window(complete, start="2002-01-01", end="2007-12-31")
Mod <- hydromad(cal, sma="sacramento", routing = "hbvrouting")
Mod <- update(Mod, cal)
print(Mod)
#other optimization methods take a longggggg time
rmse <- hmadstat("RMSE")
kge <- hmadstat("KGE")
Fit <-fitByOptim(Mod, kge)

#Returned Data and stats
summary(Fit)
obs <- observed(Fit)
sim <- fitted(Fit)
winobs <-window(obs, start="1996-01-01", end= "1997-01-01")
winsim <- window(sim, start="1996-01-01", end= "1997-01-01")

print(rmse)
#Plots
plot(winobs, type='l', col="blue", xlab = "Time (days)", ylab = "Observed Q (mm/day)")
par(new=TRUE)
plot(winsim,axes = FALSE, type = 'l', col = 'red', xlab= "", ylab="")
axis(4)
mtext("Simulated Q", side = 4, line= 2.5)

plot(obs, sim, xlim=c(0,10), ylim=c(0,10), xlab="Observed Q", ylab="Simulated Q")
xyplot(optimtrace(Fit), type='b', xlab = "Function Count", ylab="objective function value")
xyplot(Fit, ylim=c(0,10), ylab='Q mm/day')

#checking water balance
yearP <- window(P, start=as.Date("1996-01-01"), end=as.Date("1997-01-01"))
yearQ <- window(Q, start="1996-01-01", end= "1997-01-01")
yearE <- window(E, start="1996-01-01", end= "1997-01-01")
print(range(yearE))
sumP <- sum(yearP)
sumQ <- sum(yearQ)
sumE <- sum(yearE)
out <-sum(yearQ,yearE)
ratio <- out/sumP
dif <- (sumP - out)
print(paste("Yearly PET:", sumE))
print(paste("Yearly P:", sumP))
print(paste("Yearly Q", sumQ))
print(paste("Outflow:",out))
print(paste("Inflow:", into))
print(paste("Mass Balance Ratio:",ratio))
print(paste("Change in storage:", dif))