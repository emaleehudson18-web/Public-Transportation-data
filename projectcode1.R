pacman::p_load(ggplot2,
               tidyverse,
               fastDummies,
               dplyr,
               stargazer,
               readr)

data3 <- read_csv("data3.csv")
View(data3)


stargazer(as.data.frame(data3),
          type="html",
          out = "sumstatsPTproject2.doc",
          summary.stat = c("n",
                           "mean",
                           "sd",
                           "min",
                           "median",
                           "max"))
browseURL("sumstatsPTproject2.doc")


#filtering outliers in the data set
wo_usage_outliers <- filter(data3,usage < 100)
wo_useandprof_out <- filter(wo_usage_outliers, Profit > -10000000)
wo_popdensserv_outliers <- filter(data3, PopDensService < 50000)


ggplot() +
  theme_bw() +
  geom_point(aes(x = wo_usage_outliers$usage,
                 y = wo_popdensserv_outliers$PopDensService))+
  labs(x = "Usage",
       y = "Pop. Density of Service Area")

ggplot() +
  theme_bw() +
  geom_point(aes(x = wo_useandprof_out$AvgFaresPerTrip,
                 y = wo_useandprof_out$Profit))+
  labs(x = "Fares per Trip",
       y = "Profit")




#regressions
reguse1 <- lm(usage~PopDensity+PopDensService+Train+Bus+popserved+
             areaserved+AvgFaresPerTrip+
             AvgTripLength+TOS+Mode, data = data3)
summary(reguse1)

reguse2 <- lm(usage~PopDensService+Train+Bus+popserved+
                AvgFaresPerTrip+AvgTripLength+TOS, data = data3)
summary(reguse2)

reguse3 <- lm(usage~Train+Bus+popserved+AvgFaresPerTrip+
                AvgTripLength+TOS, data = data3)
summary(reguse3)

ehatuse <- reguse3$residuals

regprof1 <- lm(Profitdum~PopDensity+PopDensService+Train+Bus+popserved+
                 areaserved+AvgFaresPerTrip+
                 AvgTripLength+TOS+Mode, data = data3)
summary(regprof1)

regprof2 <- lm(Profitdum~Train+Bus+AvgFaresPerTrip+
                 AvgTripLength+TOS, data = data3)
summary(regprof2)

regprof3 <- lm(Profitdum~usage, data = data3)
summary(regprof3)

regprof4 <- lm(Profitdum~PopDensService+Train+Bus+
                 AvgFaresPerTrip+
                 AvgTripLength+usage, data = data3)
summary(regprof4)

ehatprof <- regprof4$residuals

#tables of both regressions
stargazer(regprof1, reguse1,
          type="html",
          column.separate = c(1,1,1), 
          column.labels = c("Profit Reg","Usage Reg"),
          out="regs1.doc",
          dep.var.labels = "",
          covariate.labels = c(),
          add.lines = list(c("Akaike Inf. Crit.", format(round(AIC(regprof1), 3), nsmall = 3),
                             format(round(AIC(reguse1), 3), nsmall = 3))),
          omit.stat = c("f","ser"),
          style = "aer")
browseURL("regs1.doc") 

stargazer(regprof2, reguse2,
          type="html",
          column.separate = c(1,1,1), 
          column.labels = c("2nd Profit Reg","2nd Usage Reg"),
          out="regs2.doc",
          dep.var.labels = "",
          covariate.labels = c(),
          add.lines = list(c("Akaike Inf. Crit.", format(round(AIC(regprof2), 3), nsmall = 3),
                             format(round(AIC(reguse2), 3), nsmall = 3))),
          omit.stat = c("f","ser"),
          style = "aer")
browseURL("regs2.doc") 

stargazer(regprof3, reguse3,
          type="html",
          column.separate = c(1,1,1), 
          column.labels = c("3rd Profit Reg","3rd Usage Reg"),
          out="regs3.doc",
          dep.var.labels = "",
          covariate.labels = c(),
          add.lines = list(c("Akaike Inf. Crit.", format(round(AIC(regprof3), 3), nsmall = 3),
                             format(round(AIC(reguse3), 3), nsmall = 3))),
          omit.stat = c("f","ser"),
          style = "aer")
browseURL("regs3.doc") 

stargazer(regprof4,
          type="html",
          column.separate = c(1,1,1), 
          column.labels = c("4th Profit Reg"),
          out="regs4.doc",
          dep.var.labels = "",
          covariate.labels = c(),
          add.lines = list(c("Akaike Inf. Crit.", format(round(AIC(regprof4), 3), nsmall = 3))),
          omit.stat = c("f","ser"),
          style = "aer")
browseURL("regs4.doc") 

#more model selection criteria
BIC(reguse1)
BIC(reguse2)
BIC(reguse3)
BIC(regprof1)
BIC(regprof2)
BIC(regprof3)
BIC(regprof4)

#Multicollinearity
#calculating correlation
#profit regression
cor(data3$PopDensService, data3$Train)
cor(data3$PopDensService, data3$Bus)
cor(data3$PopDensService, data3$AvgFaresPerTrip)
cor(data3$PopDensService, data3$AvgTripLength)
cor(data3$PopDensService, data3$usage)
cor(data3$Train, data3$Bus)
cor(data3$Train, data3$AvgFaresPerTrip)
cor(data3$Train, data3$AvgTripLength)
cor(data3$Train, data3$usage)
cor(data3$Bus, data3$AvgFaresPerTrip)
cor(data3$Bus, data3$AvgTripLength)
cor(data3$Bus, data3$usage)
cor(data3$AvgFaresPerTrip, data3$AvgTripLength)
cor(data3$AvgFaresPerTrip, data3$usage)
cor(data3$AvgTripLength, data3$usage)

#usage regression
cor(data3$PopDensService, data3$Train)
cor(data3$PopDensService, data3$Bus)
cor(data3$PopDensService, data3$popserved)
cor(data3$PopDensService, data3$AvgFaresPerTrip)
cor(data3$PopDensService, data3$AvgTripLength)
cor(data3$Train, data3$Bus)
cor(data3$Train, data3$popserved)
cor(data3$Train, data3$AvgFaresPerTrip)
cor(data3$Train, data3$AvgTripLength)
cor(data3$Bus, data3$popserved)
cor(data3$Bus, data3$AvgFaresPerTrip)
cor(data3$Bus, data3$AvgTripLength)
cor(data3$popserved, data3$AvgFaresPerTrip)
cor(data3$popserved, data3$AvgTripLength)
cor(data3$AvgFaresPerTrip, data3$AvgTripLength)

#Making plots
ggplot() +
  theme_bw() +
  geom_point(aes(x = data3$AvgTripLength,
                 y = data3$AvgFaresPerTrip))+
  labs(x = "Avg. Trip length (miles)",
       y = "Avg. Fares per Trip (in dollars)")

ggplot() +
  theme_bw() +
  geom_point(aes(x = wo_usage_outliers$Bus,
                 y = wo_usage_outliers$usage))+
  labs(x = "Bus",
       y = "Usage")

ggplot() +
  theme_bw() +
  geom_point(aes(x = data3$Train,
                 y = data3$AvgTripLength))+
  labs(x = "Train",
       y = "Avg. Trip Length (miles)")

#Heteroskedasticity
#save residuals of all the regressions
ehat2use <- ehatuse*ehatuse
ehat2prof <- ehatprof*ehatprof

#plotting residuals against variables
ggplot() +
  theme_bw() +
  geom_hline(yintercept = 0) +
  geom_point(aes(x = data3$PopDensService,
                 y = ehat2prof))+
  labs(x = "Pop. Density of Service Area",
       y = "Residual")

ggplot() +
  theme_bw() +
  geom_hline(yintercept = 0) +
  geom_point(aes(x = data3$Train,
                 y = ehat2prof))+
  labs(x = "Train",
       y = "Residual")

ggplot() +
  theme_bw() +
  geom_hline(yintercept = 0) +
  geom_point(aes(x = data3$Bus,
                 y = ehat2prof))+
  labs(x = "Bus",
       y = "Residual")

ggplot() +
  theme_bw() +
  geom_hline(yintercept = 0) +
  geom_point(aes(x = data3$AvgFaresPerTrip,
                 y = ehat2prof))+
  labs(x = "Avg. Fares per Trip (in dollars)",
       y = "Residual")

ggplot() +
  theme_bw() +
  geom_hline(yintercept = 0) +
  geom_point(aes(x = data3$AvgTripLength,
                 y = ehat2prof))+
  labs(x = "Avg. Trip Length (in miles)",
       y = "Residual")

ggplot() +
  theme_bw() +
  geom_hline(yintercept = 0) +
  geom_point(aes(x = data3$usage,
                 y = ehat2prof))+
  labs(x = "Usage",
       y = "Residual")

ggplot() +
  theme_bw() +
  geom_hline(yintercept = 0) +
  geom_point(aes(x = data3$PopDensService,
                 y = ehat2use))+
  labs(x = "Pop. Density of Service Area",
       y = "Residual")

ggplot() +
  theme_bw() +
  geom_hline(yintercept = 0) +
  geom_point(aes(x = data3$Train,
                 y = ehat2use))+
  labs(x = "Train",
       y = "Residual")

ggplot() +
  theme_bw() +
  geom_hline(yintercept = 0) +
  geom_point(aes(x = data3$Bus,
                 y = ehat2use))+
  labs(x = "Bus",
       y = "Residual")

ggplot() +
  theme_bw() +
  geom_hline(yintercept = 0) +
  geom_point(aes(x = data3$popserved,
                 y = ehat2use))+
  labs(x = "Pop. Served",
       y = "Residual")

ggplot() +
  theme_bw() +
  geom_hline(yintercept = 0) +
  geom_point(aes(x = data3$AvgFaresPerTrip,
                 y = ehat2use))+
  labs(x = "Avg. Fares Per Trip (in dollars)",
       y = "Residual")

ggplot() +
  theme_bw() +
  geom_hline(yintercept = 0) +
  geom_point(aes(x = data3$AvgTripLength,
                 y = ehat2use))+
  labs(x = "Avg. Trip Length (in miles)",
       y = "Residual")

ggplot() +
  theme_bw() +
  geom_hline(yintercept = 0) +
  geom_point(aes(x = data3$TOS,
                 y = ehat2use))+
  labs(x = "Type of Service",
       y = "Residual")

#Whites test
white <- lm(ehat2prof~PopDensService+Train+Bus+
              AvgFaresPerTrip+
              AvgTripLength+usage+PopDensService*PopDensService+
              Train*Train+Bus*Bus+AvgFaresPerTrip*AvgFaresPerTrip+
              AvgTripLength*AvgTripLength+usage*usage+
              PopDensService*Train+PopDensService*Bus+
              PopDensService*AvgFaresPerTrip+PopDensService*AvgTripLength+
              PopDensService*usage+Train*Bus+Train*AvgFaresPerTrip+
              Train*AvgTripLength+Train*usage+Bus*AvgFaresPerTrip+
              Bus*AvgTripLength+Bus*usage+AvgFaresPerTrip*AvgTripLength+
              AvgFaresPerTrip*usage+AvgTripLength*usage
            , data = data3)
summary(white)
coeftest(regprof4)
Whitetest <- coeftest(regprof4)
stargazer(Whitetest,
          type="html",
          column.separate = c(4), 
          column.labels = c("Estimate"),
          out="whiteuse1.doc",
          dep.var.labels = "",
          covariate.labels = c(),
          keep.stat = c("aic"),
          style = "aer")
browseURL("whiteuse1.doc")



