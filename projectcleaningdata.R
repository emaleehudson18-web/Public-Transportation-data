#New variables
Project1$Profit <- 
  Project1$`Fares FY` - Project1$`Operating Expenses FY`
Project1$PopDensity <- 
  Project1$`UZA Population`/Project1$`UZA Area SQ Miles`
Project1$PopDensService <- 
  Project1$`Service Area Population`/Project1$`Service Area SQ Miles`
Project1$popserved <- 
  Project1$`Service Area Population`/Project1$`UZA Population`
Project1$areaserved <- 
  Project1$`Service Area SQ Miles`/Project1$`UZA Area SQ Miles`

#no more na
Project2 <- Project1 %>%
  filter(is.na(`Passenger Miles FY`) == F) 

#Another variable
Project2$usage <- 
  Project2$`Unlinked Passenger Trips FY`/Project2$`Service Area Population`
View(Project2)


#Filter out inactive status
Project3 <- Project2 %>%
  filter(Active =='Active')
View(Project3)

#take out 4 digit ID column
Project4 <- Project3[,-2]
Project4 <- Project4[,-5]
Project4 <- Project4[,-5]
Project4 <- Project4[,-1]
Project5 <- Project4[,-13]
Project5 <- Project5[,-13]
Project5 <- Project5[,-13]
View(Project5)

#dummy variables, not putting a 1 next to what I want
Project1$Train <- 
  ifelse(Project1$Mode == "HR"|Project1$Mode == "CR"|Project1$Mode == "YR"|Project1$Mode == "MG"|Project1$Mode == "AR",1,0)
Project5$Bus <- 
  ifelse(Project5$Mode == "MB"|Project5$Mode == "CB"|Project5$Mode == "RB",1,0)


#Summary stats
stargazer(as.data.frame(Project5),
          type="html",
          out = "sumstatsPTproject.doc",
          summary.stat = c("n",
                           "mean",
                           "sd",
                           "min",
                           "median",
                           "max"))
browseURL("sumstatsPTproject.doc")

write.table(Project5, file = "data.csv", row.names = F, sep = ",")
browseURL("data.csv")

data3 <- data2 %>%
  filter(is.na(AvgTripLength) == F) 



#improvements to clean data
PTdataclean$Profitdum <- ifelse(PTdataclean$Profit > 0 ,1,0)

Project1 <-PTdataclean[!(PTdataclean$Mode == "SR"),]

table(Project1$Mode)
table(data3$TOS)

#combining all train categories
Project1$Train <- 
  ifelse(Project1$Mode == "HR"|Project1$Mode == "CR"|Project1$Mode == "YR"|
           Project1$Mode == "MG"|Project1$Mode == "AR",1,0)

Project2 <-Project1[!(Project1$Mode == "VP"),]
Project3 <-Project2[!(Project2$Mode == "CC"),]
Project4 <-Project3[!(Project3$Mode == "IP"),]
Project5 <-Project4[!(Project4$Mode == "TB"),]
Project6 <-Project5[!(Project5$Mode == "TR"),]
Project7 <-Project6[!(Project6$Mode == "PB"),]
table(Project7$Mode)

FinalClean <- Project7
FinalClean <- FinalClean %>% rename_at('Average Fares per Trip FY', ~'AvgFaresPerTrip')
FinalClean <- FinalClean %>% rename_at('Average Trip Length FY', ~'AvgTripLength')
write.table(FinalClean, file = "data2.csv", row.names = F, sep = ",")
browseURL("data2.csv")
#non-cleaning work
write.table(data3, file = "data3.csv", row.names = F, sep = ",")
browseURL("data3.csv")
data3[is.na(data3) | data3=="Inf"] = NA



