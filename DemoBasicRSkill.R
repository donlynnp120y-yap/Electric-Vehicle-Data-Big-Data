#Electric Vehicle Population Data
library(ggplot2)
ev_car<-read.csv("export.csv", stringsAsFactors = FALSE)
View(ev_car)

dim(ev_car)
head(ev_car)
str(ev_car)
nrow(ev_car)
ncol(ev_car)
names(ev_car)

# Data Cleaning:
# Records with an electric range of 0 belong to the "Eligibility unknown as battery range has not been researched"
# category. Therefore, zero and missing values are excluded from electric range calculations
colSums(is.na(ev_car))

table(ev_car$Electric.Vehicle.Type)
      
sum(is.na(ev_car$Electric.Range))
sum(ev_car$Electric.Range==0, na.rm=TRUE)

table(ev_car$Clean.Alternative.Fuel.Vehicle..CAFV..Eligibility,
      ev_car$Electric.Range == 0)

ev_range_data <- subset(
  ev_car,
  !is.na(Electric.Range) & Electric.Range > 0
)

nrow(ev_range_data)

bevdata<-subset(ev_car, Electric.Vehicle.Type=="Battery Electric Vehicle (BEV)") 

phevdata<-subset(ev_car, Electric.Vehicle.Type=="Plug-in Hybrid Electric Vehicle (PHEV)")

nrow(bevdata)
nrow(phevdata)

calculate_ave<-function(range){
  valid_range<-range[!is.na(range)& range>0]
  total<-sum(valid_range)
  count<-length(valid_range)
  average<-total/count
  return(average)
}

average_range<-calculate_ave(ev_car$Electric.Range)
print(average_range)

summary(ev_car$Electric.Range)
class(ev_car$Electric.Range)
head(ev_car$Electric.Range, 10)

bevaverage<-calculate_ave(bevdata$Electric.Range)
phevaverage<-calculate_ave(phevdata$Electric.Range)

print(bevaverage)
print(phevaverage)

range_comparison<-data.frame(
  Vehicle_type=c("BEV", "PHEV"),
  Average_Range=c(bevaverage, phevaverage)
)
  
print(range_comparison)

# Descriptive Statistics by Vehicle Type (Mean, Median, Standard Deviation, and length)
aggregate(Electric.Range~Electric.Vehicle.Type,data=ev_range_data, FUN=mean)

aggregate(Electric.Range~Electric.Vehicle.Type,data=ev_range_data, FUN=median)

aggregate(Electric.Range~Electric.Vehicle.Type,data=ev_range_data, FUN=sd)

aggregate(Electric.Range~Electric.Vehicle.Type,data=ev_range_data, FUN=length)


#Null Hypothesis: There is no difference between the average electric range of BEV and 
#PHEV vehicle type. 
#Alternative Hypothesis: There is a difference between the average electric range of BEV and
#PHEV vehicle type. 

bevvalid<-bevdata$Electric.Range[!is.na(bevdata$Electric.Range)&
    bevdata$Electric.Range>0
    ]

phevvalid<-phevdata$Electric.Range[!is.na(phevdata$Electric.Range)&
   phevdata$Electric.Range>0
   ]

t.test(bevvalid, phevvalid)

length(bevvalid)
length(phevvalid)

mean(bevvalid)
mean(phevvalid)

#Since p-value < 0.05, we reject the null hypothesis. 
#There is strong statistical evidence that the average electric ranges differ
#between BEVs and PHEVs.

correlation_data<-subset(ev_car, 
    !is.na(Model.Year)&
    !is.na(Electric.Range)&
    Electric.Range > 0
)

cor.test(correlation_data$Model.Year, correlation_data$Electric.Range, method="pearson")
#The correlation coefficient is approximately -0.29,meaning a negative 
#linear relationship. 


#Which Vehicle Manufacturer has the highest average electric range?
manufacturer_av<-aggregate(Electric.Range~Make, data=subset(ev_car, Electric.Range>0), FUN=mean, na.rm=TRUE)

manufacturer_av<-manufacturer_av[order(manufacturer_av$Electric.Range, decreasing=TRUE),]

head(manufacturer_av, 10)

hist(ev_car$Electric.Range[!is.na(ev_car$Electric.Range)& ev_car$Electric.Range > 0],  main="Distribution of Recorded Electric Range", xlab="Miles", col="lightblue")

ggplot(range_comparison, aes(x=Vehicle_type, y=Average_Range, fill= Vehicle_type))+ geom_col()+
  labs(title="Average Electric Range by Vehicle Type",x="Vehicle Type", y="Average Electric Range (Miles)"
)

topmanu<-head(manufacturer_av)
barplot(topmanu$Electric.Range, names.arg=topmanu$Make,main="Top Manufacturers by Average Electric range", ylab="Average Electrical Range (Miles)",las=2,cex.names=0.55,col="lightblue")

ev_analysis <- subset(ev_car,
  Electric.Vehicle.Type %in% c(
    "Battery Electric Vehicle (BEV)",
    "Plug-in Hybrid Electric Vehicle (PHEV)") &
    is.finite(Electric.Range) & Electric.Range > 0 &
    is.finite(Model.Year)
)

ev_analysis$Electric.Vehicle.Type <- factor(
  ev_analysis$Electric.Vehicle.Type,
  levels = c(
    "Battery Electric Vehicle (BEV)",
    "Plug-in Hybrid Electric Vehicle (PHEV)"
  ),
  labels = c("BEV", "PHEV")
)

# Boxplot: Electric Range by Vehicle Type
boxplot(Electric.Range~Electric.Vehicle.Type, data=ev_analysis, main="Electric Range Distribution by Vehicle Type",
        xlab="Vehicle Type", ylab="Electric Range (Miles)", col=c("lightblue", "salmon"))


# Summarize average range and number of records by year and vehicle type
yearly_means <- aggregate(
  Electric.Range ~ Model.Year + Electric.Vehicle.Type,
  data = ev_analysis,
  FUN = mean
)

yearly_counts <- aggregate(
  Electric.Range ~ Model.Year + Electric.Vehicle.Type,
  data = ev_analysis,
  FUN = length
)

yearly_means
yearly_counts

ev_clean<-subset(ev_car, !is.na(Electric.Range)&Electric.Range>0)
dim(ev_clean)
write.csv(ev_clean, "ElectricVehicle_cleaned.csv", row.names=FALSE)
