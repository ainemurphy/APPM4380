missdata<- read.csv("~/Desktop/APPM4380/APPM4380 Rivers Project 3/Full Mississippi Data - utm_bulk_results (9).csv")

library(ggplot2)
library(dplyr)
library(knitr)
library(tidyr)
#looking at structure of data
str(missdata,width = 84, strict.width = "cut")

#removing irrelevant variables
missdata<- select(missdata, -UTM,-Zone,-X, -X.1)
#appropriate names
missdata <- rename(missdata,
                   "Wavelength apex index" = "Index.of.apex.1",
                   "Population density index" = "X.2",
                   "Population density" = "X.3",
                   "Width 2019" = "width_m_2019")

str(missdata,width = 84, strict.width = "cut")

missdata$`Population density`<- as.numeric(missdata$`Population density`)

ggplot(missdata, aes(y = Width.index., x = `Population density`))+
  geom_point()+
  labs(title = "Width vs population density",
       y = "Width",
       x = "Population density")

miss_widthvspop<-lm(missdata$`Population density`~missdata$Width.index.)
summary(miss_widthvspop)

summary(missdata$Meander.wavelength)
# max value way too high to be realistic

missdata$Meander.wavelength[missdata$Meander.wavelength>10000] <- NA

ggplot(missdata,aes(x = `Population density`, y = Meander.wavelength))+
  geom_point()+
  labs(title = "Population density Vs Meander Wavelength",
       x = "Population Density",
       y = "Meander Wavelength")

miss_wavevspop<- lm(missdata$`Population density`~ missdata$Meander.wavelength)
summary(miss_wavevspop)

  miss_waveandwidthvspop<- lm(missdata$Width.index. + missdata$Meander.wavelength ~ 
                              missdata$`Population density`)

summary(miss_waveandwidthvspop)

Amazondata<- read.csv("~/Desktop/APPM4380/APPM4380 Rivers Project 3/Amazon_Curvature_Width_Yearly_RstudioAnalysis - Amazon_Curvature_Width_Yearly.csv")
str(Amazondata)
Amazondata<- select(Amazondata, -X,-curvature, -point_id, -Coords.for.pop.dens,-X.1)
Amazondata<- rename(Amazondata, 
                    "Population density" = "X.2",
                    "Width 2020" = "width_m_2020",
                    "Width index" = "X.3")
Amazondata$`Population density`<- as.numeric(Amazondata$`Population density`)
Amazondata$`Width index`[Amazondata$`Width index`< 50] <- NA
ggplot(Amazondata, aes(y = `Width index`, x = `Population density`))+
  geom_point()+
  labs(title = "Width vs population density",
       y = "Width",
       x = "Population density")

Amazon_widthvspop<-lm(Amazondata$`Population density`~Amazondata$`Width index`)
summary(Amazon_widthvspop)

ggplot(Amazondata,aes(x = `Population density`, y = Wavelength))+
  geom_point()+
  labs(title = "Population density Vs Meander Wavelength",
       x = "Population Density",
       y = "Meander Wavelength")

Amazon_wavevspop<- lm(Amazondata$`Population density`~ Amazondata$Wavelength)
summary(Amazon_wavevspop)

Amazon_waveandwidthvspop<- lm(Amazondata$`Width index` + Amazondata$Wavelength~ 
                                Amazondata$`Population density`)

summary(Amazon_waveandwidthvspop)
