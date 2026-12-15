

install.packages("readxl")

library(readxl)
# setwd("/home/mostafa-medhat-jr/Downloads")
df<-read_excel("Total annual litterfall SI.xlsx", sheet = "litterfall",na = c("","NA","#VALUE!","NaN"))
# str(df)
litterfall <- as.data.frame(df)
#nrow(litterfall)

chName<- function(litterfall){
  
  names(litterfall)[names(litterfall) == "Reproduction and Others(Mg per ha per yr)"] <- "Reproduction"
  names(litterfall)[names(litterfall) == "Altitude(m)"] <- "Altitude"
  names(litterfall)[names(litterfall) == "MAP(mm)"] <- "MAP"
  names(litterfall)[names(litterfall) == "Age(year)"] <- "Age"
  names(litterfall)[names(litterfall) == "DBH(cm)"] <- "DBH"
  names(litterfall)[names(litterfall) == "Height(m)"] <- "Height"
  names(litterfall)[names(litterfall) == "Density(trees per ha)"] <- "Density"
  names(litterfall)[names(litterfall) == "Leaf(Mg per ha per yr)"] <- "Leaf"
  names(litterfall)[names(litterfall) == "Branch(Mg per ha per yr)"] <- "Branch"
  names(litterfall)[names(litterfall) == "Total(Mg per ha per yr)"] <- "Total"
  names(litterfall)[names(litterfall) == "Forest type"] <- "ForestType"
  names(litterfall)[names(litterfall) == "Measurement interval"] <- "MeasurementINT"
  names(litterfall)[names(litterfall) == "Trap size(mm)"] <- "TrapSize"
  names(litterfall)[names(litterfall) == "Stand origin"] <- "StandOrigin"
  
  return (litterfall)
  
}

editInData<-function(litterfall){
  
  str(litterfall)
  #convert the data types 
  litterfall$Reproduction<- as.numeric(litterfall$Reproduction)
  litterfall$ForestType <- as.factor(litterfall$ForestType)
  litterfall$StandOrigin<- as.factor(litterfall$StandOrigin)
  litterfall$MeasurementINT<- as.factor(litterfall$MeasurementINT)
  litterfall$TrapSize<- as.factor(litterfall$TrapSize)
  
  # plot(
  #   litterfall[, c("site",
  #     "Latitude", "Longitude", "Altitude",
  #     "MAT", "MAP", "Age", "DBH",
  #     "Height", "Density", "Total"
  #   )],
  #   col = "red"
  # )

  # boxplot(
  #   Total ~ ForestType,
  #   data = litterfall,
  #   col = "blue",
  #   main = "Forest Type vs Total Litterfall",
  #   xlab = "Forest Type",
  #   ylab = "Total"
  # )
  # boxplot(
  #   Total ~ StandOrigin,
  #   data = litterfall,
  #   col = "red",
  #   main = "Stand Origin vs Total Litterfall",
  #   xlab = "Stand Origin",
  #   ylab = "Total"
  # )
  # 


  #======================================================================
  #drop features that arenot effective
  litterfall$ID<-NULL
  litterfall$Source<-NULL
  litterfall$DBH<-NULL
  litterfall$Density<-NULL
  litterfall$Height<-NULL
  litterfall$Reproduction<-NULL
  litterfall$Leaf<-NULL
  litterfall$Branch<-NULL
  
  
  
  #litterfall$site<-NULL
  
  return (litterfall)
  
}

handleNullValues<-function(litterfall){
  nameColumns <- c("Latitude", "Longitude", "Altitude","MAT", "MAP", "Age", "DBH", "Height",
                    "Density", "Leaf",
                    "Branch", "Reproduction", "Total"
  )
  
  for (col in nameColumns) {
    newValue <- median(litterfall[[col]], na.rm = TRUE)
    litterfall[[col]][is.na(litterfall[[col]])] <- newValue
  }

  litterfall <- na.omit(litterfall)
  #print(nrow(litterfall))
  #str(litterfall)
  #summary(litterfall)
  
  return(litterfall)
}

rmOutliers<-function(litterfall){
  nameColumns <- c( "Latitude", "Longitude", "Altitude","MAT", "MAP", "Age", "DBH", "Height",
                    "Density", "Leaf",
                    "Branch", "Total"
  )
  
  for (col in nameColumns) {
    q1 <- quantile(litterfall[[col]], 0.25)
    q3 <- quantile(litterfall[[col]], 0.75)
    IQR <- q3 - q1
    low.bound <- q1 - (2 * IQR)
    high.bound <- q3 + (2 * IQR)
    litterfall[[col]][litterfall[[col]] < low.bound] <- low.bound
    litterfall[[col]][litterfall[[col]] > high.bound] <- high.bound
  }
    return (litterfall)
    
  }

# handleInconsistData<-function(litterfall){
#     total <- litterfall$Leaf + litterfall$Branch + litterfall$Reproduction
#     litterfall <- litterfall[litterfall$Total>= total,]
#     return(litterfall)
#   }
  
preprocessing<-function(litterfall){
    litterfall<-chName(litterfall)
    litterfall<-editInData(litterfall)
    litterfall<-handleNullValues(litterfall)
    #litterfall<-handleInconsistData(litterfall)
    litterfall<-rmOutliers(litterfall)
    #sum(duplicated(litterfall))
    litterfall <- unique(litterfall)
    #print(nrow(litterfall))
    return (litterfall)
    
  }
  

  litterfall<-preprocessing(litterfall)
 # print(nrow(litterfall))
  # summary(litterfall)
  
litterfallTrainDt <- rbind(litterfall[1:180,],
                 litterfall[241:420, ],
                 litterfall[481:660, ],
                 litterfall[721:859, ]
)
  
litterfallTestDt <- rbind(
  litterfall[181:240, ],
  litterfall[421:480, ],
  litterfall[661:720, ]
)

# summary(litterfallTrainDt)
# summary(litterfallTestDt)


