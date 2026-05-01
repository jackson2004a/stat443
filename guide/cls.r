## Function for predicting class posterior probabilities of Diabetes
## Code produced by GUIDE 46.1 on 4/26/26 at 20:6
guide_predict <- function(){
 if(!is.na(Age) & Age <= 52.5000000000 ){
   if(is.na(BMI) | BMI <= 36.9050000000 ){
     nodeid <- 4
     predclass <- "No"
     posterior <- c( 0.97253E+00, 0.27471E-01)
   } else {
     if(!is.na(Age) & Age <= 48.5000000000 ){
       nodeid <- 10
       predclass <- "No"
       posterior <- c( 0.89593E+00, 0.10407E+00)
     } else {
       catvalues <- c("Several")
       if(Depressed %in% catvalues){
         nodeid <- 22
         predclass <- "No"
         posterior <- c( 0.99999E+00, 0.13281E-04)
       } else {
         if(!is.na(Weight) & !is.na(AlcoholDay) &  2.71600556334  * AlcoholDay + Weight <= 155.570041725 ){
           nodeid <- 46
           predclass <- "No"
           posterior <- c( 0.85714E+00, 0.14286E+00)
         } else {
           nodeid <- 47
           predclass <- "Yes"
           posterior <- c( 0.20588E+00, 0.79412E+00)
         }
       }
     }
   }
 } else {
   if(is.na(TotChol) | TotChol <= 4.23000000000 ){
     if(!is.na(BMI) & BMI <= 31.6700000000 ){
       catvalues <- c("Hispanic","White")
       if(Race1 %in% catvalues){
         if(!is.na(BPDiaAve) & BPDiaAve <= 64.5000000000 ){
           if(is.na(HomeRooms) | HomeRooms <= 9.50000000000 ){
             if(!is.na(HomeRooms) & HomeRooms <= 5.50000000000 ){
               if(!is.na(HomeRooms) & !is.na(Pulse) &  0.176668500301E-01  * Pulse + HomeRooms <= 6.21901265207 ){
                 if(!is.na(BMI) & !is.na(BPSysAve) &  0.150206726756  * BPSysAve + BMI <= 48.3420812051 ){
                   nodeid <- 768
                   predclass <- "No"
                   posterior <- c( 0.90476E+00, 0.95238E-01)
                 } else {
                   nodeid <- 769
                   predclass <- "Yes"
                   posterior <- c( 0.12041E-03, 0.99988E+00)
                 }
               } else {
                 nodeid <- 385
                 predclass <- "Yes"
                 posterior <- c( 0.12041E-03, 0.99988E+00)
               }
             } else {
               nodeid <- 193
               predclass <- "No"
               posterior <- c( 0.84286E+00, 0.15714E+00)
             }
           } else {
             nodeid <- 97
             predclass <- "Yes"
             posterior <- c( 0.16667E+00, 0.83333E+00)
           }
         } else {
           nodeid <- 49
           predclass <- "No"
           posterior <- c( 0.86631E+00, 0.13369E+00)
         }
       } else {
         catvalues <- c("None")
         if(Depressed %in% catvalues){
           catvalues <- c("Yes")
           if(PhysActive %in% catvalues){
             if(!is.na(Weight) & Weight <= 73.4000000000 ){
               nodeid <- 200
               predclass <- "No"
               posterior <- c( 0.68182E+00, 0.31818E+00)
             } else {
               nodeid <- 201
               predclass <- "Yes"
               posterior <- c( 0.25000E+00, 0.75000E+00)
             }
           } else {
             if(!is.na(SleepHrsNight) & SleepHrsNight <= 6.50000000000 ){
               nodeid <- 202
               predclass <- "No"
               posterior <- c( 0.87097E+00, 0.12903E+00)
             } else {
               if(is.na(BMI) | is.na(TotChol) |  -0.373060076892  * TotChol + BMI <= 24.0937963009 ){
                 nodeid <- 406
                 predclass <- "No"
                 posterior <- c( 0.93333E+00, 0.66667E-01)
               } else {
                 nodeid <- 407
                 predclass <- "Yes"
                 posterior <- c( 0.12041E-03, 0.99988E+00)
               }
             }
           }
         } else {
           nodeid <- 51
           predclass <- "Yes"
           posterior <- c( 0.41463E+00, 0.58537E+00)
         }
       }
     } else {
       if(!is.na(Age) & Age <= 57.5000000000 ){
         if(!is.na(SleepHrsNight) & SleepHrsNight <= 7.50000000000 ){
           nodeid <- 52
           predclass <- "No"
           posterior <- c( 0.94595E+00, 0.54054E-01)
         } else {
           catvalues <- c("No")
           if(SmokeNow %in% catvalues){
             nodeid <- 106
             predclass <- "No"
             posterior <- c( 0.99999E+00, 0.13281E-04)
           } else {
             nodeid <- 107
             predclass <- "Yes"
             posterior <- c( 0.12041E-03, 0.99988E+00)
           }
         }
       } else {
         catvalues <- c("Yes")
         if(SleepTrouble %in% catvalues){
           if(!is.na(BPDiaAve) & BPDiaAve <= 49.5000000000 ){
             nodeid <- 108
             predclass <- "No"
             posterior <- c( 0.90000E+00, 0.10000E+00)
           } else {
             nodeid <- 109
             predclass <- "Yes"
             posterior <- c( 0.10526E+00, 0.89474E+00)
           }
         } else {
           catvalues <- c("Divorced","LivePartner","Separated")
           if(MaritalStatus %in% catvalues){
             nodeid <- 110
             predclass <- "Yes"
             posterior <- c( 0.13793E+00, 0.86207E+00)
           } else {
             catvalues <- c("Several")
             if(Depressed %in% catvalues){
               nodeid <- 222
               predclass <- "Yes"
               posterior <- c( 0.12041E-03, 0.99988E+00)
             } else {
               catvalues <- c("9_11th_Grade","High_School")
               if(Education %in% catvalues){
                 nodeid <- 446
                 predclass <- "No"
                 posterior <- c( 0.92000E+00, 0.80000E-01)
               } else {
                 if(!is.na(HHIncomeMid) & HHIncomeMid <= 35000.0000000 ){
                   if(!is.na(Pulse) & Pulse <= 69.0000000000 ){
                     nodeid <- 1788
                     predclass <- "Yes"
                     posterior <- c( 0.28571E+00, 0.71429E+00)
                   } else {
                     nodeid <- 1789
                     predclass <- "No"
                     posterior <- c( 0.93750E+00, 0.62500E-01)
                   }
                 } else {
                   if(!is.na(Age) & !is.na(UrineVol1) &  0.857927601773E-01  * UrineVol1 + Age <= 82.6314357465 ){
                     nodeid <- 1790
                     predclass <- "Yes"
                     posterior <- c( 0.55556E-01, 0.94444E+00)
                   } else {
                     nodeid <- 1791
                     predclass <- "No"
                     posterior <- c( 0.99999E+00, 0.13281E-04)
                   }
                 }
               }
             }
           }
         }
       }
     }
   } else {
     if(!is.na(DirectChol) & DirectChol <= 1.59000000000 ){
       if(!is.na(AlcoholYear) & AlcoholYear <= 1.50000000000 ){
         if(!is.na(BPSysAve) & BPSysAve <= 125.500000000 ){
           nodeid <- 56
           predclass <- "No"
           posterior <- c( 0.84348E+00, 0.15652E+00)
         } else {
           if(!is.na(TotChol) & TotChol <= 5.39000000000 ){
             catvalues <- c("Divorced","LivePartner","Separated")
             if(MaritalStatus %in% catvalues){
               nodeid <- 228
               predclass <- "Yes"
               posterior <- c( 0.27778E+00, 0.72222E+00)
             } else {
               catvalues <- c("Yes")
               if(SleepTrouble %in% catvalues){
                 if(!is.na(HHIncomeMid) & HHIncomeMid <= 50000.0000000 ){
                   nodeid <- 916
                   predclass <- "Yes"
                   posterior <- c( 0.11111E+00, 0.88889E+00)
                 } else {
                   nodeid <- 917
                   predclass <- "No"
                   posterior <- c( 0.99999E+00, 0.13281E-04)
                 }
               } else {
                 if(!is.na(BPSysAve) & BPSysAve <= 147.500000000 ){
                   if(!is.na(Poverty) & !is.na(Pulse) &  0.274009436610E-01  * Pulse + Poverty <= 5.78846228162 ){
                     if(!is.na(Weight) & Weight <= 80.2000000000 ){
                       nodeid <- 3672
                       predclass <- "Yes"
                       posterior <- c( 0.30769E+00, 0.69231E+00)
                     } else {
                       nodeid <- 3673
                       predclass <- "No"
                       posterior <- c( 0.92308E+00, 0.76923E-01)
                     }
                   } else {
                     nodeid <- 1837
                     predclass <- "Yes"
                     posterior <- c( 0.12041E-03, 0.99988E+00)
                   }
                 } else {
                   nodeid <- 919
                   predclass <- "No"
                   posterior <- c( 0.99999E+00, 0.13281E-04)
                 }
               }
             }
           } else {
             if(!is.na(TotChol) & TotChol <= 6.72500000000 ){
               nodeid <- 230
               predclass <- "No"
               posterior <- c( 0.86567E+00, 0.13433E+00)
             } else {
               if(!is.na(HomeRooms) & HomeRooms <= 4.50000000000 ){
                 nodeid <- 462
                 predclass <- "Yes"
                 posterior <- c( 0.12041E-03, 0.99988E+00)
               } else {
                 nodeid <- 463
                 predclass <- "No"
                 posterior <- c( 0.69231E+00, 0.30769E+00)
               }
             }
           }
         }
       } else {
         if(is.na(Pulse) | Pulse <= 77.0000000000 ){
           nodeid <- 58
           predclass <- "No"
           posterior <- c( 0.87052E+00, 0.12948E+00)
         } else {
           if(!is.na(SleepHrsNight) & SleepHrsNight <= 4.50000000000 ){
             nodeid <- 118
             predclass <- "Yes"
             posterior <- c( 0.41667E+00, 0.58333E+00)
           } else {
             if(is.na(AlcoholDay) | AlcoholDay <= 4.50000000000 ){
               if(!is.na(HHIncomeMid) & HHIncomeMid <= 35000.0000000 ){
                 if(is.na(BMI) | is.na(TotChol) |  5.80072241092  * TotChol + BMI <= 70.1995119954 ){
                   catvalues <- c("9_11th_Grade","High_School")
                   if(Education %in% catvalues){
                     nodeid <- 1904
                     predclass <- "No"
                     posterior <- c( 0.94286E+00, 0.57143E-01)
                   } else {
                     if(!is.na(Age) & !is.na(Pulse) &  -0.592793172763  * Pulse + Age <= 21.5197871424 ){
                       nodeid <- 3810
                       predclass <- "No"
                       posterior <- c( 0.78571E+00, 0.21429E+00)
                     } else {
                       nodeid <- 3811
                       predclass <- "Yes"
                       posterior <- c( 0.28571E+00, 0.71429E+00)
                     }
                   }
                 } else {
                   nodeid <- 953
                   predclass <- "Yes"
                   posterior <- c( 0.21429E+00, 0.78571E+00)
                 }
               } else {
                 nodeid <- 477
                 predclass <- "No"
                 posterior <- c( 0.89157E+00, 0.10843E+00)
               }
             } else {
               if(!is.na(BPSysAve) & BPSysAve <= 125.000000000 ){
                 nodeid <- 478
                 predclass <- "Yes"
                 posterior <- c( 0.76923E-01, 0.92308E+00)
               } else {
                 nodeid <- 479
                 predclass <- "No"
                 posterior <- c( 0.75000E+00, 0.25000E+00)
               }
             }
           }
         }
       }
     } else {
       nodeid <- 15
       predclass <- "No"
       posterior <- c( 0.93026E+00, 0.69735E-01)
     }
   }
 }
 return(c(nodeid,predclass,posterior))
}
## end of function
##
##
## If desired, replace "nhanes.txt" with name of file containing new data
## New file must have at least the same variables with same names
## (but not necessarily the same order) as in the training data file
## Missing value code is converted to NA if not already NA
newdata <- read.table("nhanes.txt",header=TRUE,colClasses="character")
## node contains terminal node ID of each case
## pred.class contains predicted class
## prob contains predicted posterior probabilities
node <- NULL
pred.class <- NULL
prob <- NULL
for(i in 1:nrow(newdata)){
    Age <- as.numeric(newdata$Age[i])
    Race1 <- as.character(newdata$Race1[i])
    Education <- as.character(newdata$Education[i])
    MaritalStatus <- as.character(newdata$MaritalStatus[i])
    HHIncomeMid <- as.numeric(newdata$HHIncomeMid[i])
    Poverty <- as.numeric(newdata$Poverty[i])
    HomeRooms <- as.numeric(newdata$HomeRooms[i])
    Weight <- as.numeric(newdata$Weight[i])
    BMI <- as.numeric(newdata$BMI[i])
    Pulse <- as.numeric(newdata$Pulse[i])
    BPSysAve <- as.numeric(newdata$BPSysAve[i])
    BPDiaAve <- as.numeric(newdata$BPDiaAve[i])
    DirectChol <- as.numeric(newdata$DirectChol[i])
    TotChol <- as.numeric(newdata$TotChol[i])
    UrineVol1 <- as.numeric(newdata$UrineVol1[i])
    PhysActive <- as.character(newdata$PhysActive[i])
    AlcoholDay <- as.numeric(newdata$AlcoholDay[i])
    AlcoholYear <- as.numeric(newdata$AlcoholYear[i])
    SmokeNow <- as.character(newdata$SmokeNow[i])
    SleepHrsNight <- as.numeric(newdata$SleepHrsNight[i])
    SleepTrouble <- as.character(newdata$SleepTrouble[i])
    Depressed <- as.character(newdata$Depressed[i])
    tmp <- guide_predict()
    node <- c(node,as.numeric(tmp[1]))
    pred.class <- rbind(pred.class,tmp[2])
    prob <- rbind(prob,as.numeric(tmp[-c(1,2)]))
}
