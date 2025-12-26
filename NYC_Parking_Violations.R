#install.packages("remotes")
#remotes::install_github("mfherman/nycgeo")
library(nycgeo)
#install.packages("sf")
library(sf)
library(tidyverse)
nyc_boundaries(geography = "police")

precinct <- nyc_boundaries(geography = "police")

ggplot(precinct) +
  geom_sf()+theme_minimal()

parking<-read.csv("Parking_Violations_Issued.csv")


parking1<-select(parking,-c(No.Standing.or.Stopping.Violation,
                            Hydrant.Violation,Double.Parking.Violation,
                            No.Standing.or.Stopping.Violation,
                            Feet.From.Curb,
                            Meter.Number,
                            ))

parking_precinct<-parking1%>%
  group_by(Violation.Precinct)%>%
  summarise(Violations=n())

precinct <- nyc_boundaries(geography = "police") 
precinct1 <- mutate(precinct, police_precinct_id=as.numeric(police_precinct_id))

precinct1%>%  
  left_join(parking_precinct, by = c("police_precinct_id" = "Violation.Precinct")) %>%
  ggplot() +
  geom_sf(aes(fill = Violations))+
  scale_fill_viridis_c(name = "Parking Violations", option = "magma")+
  theme_void()+
  theme(panel.grid = element_line(color = "transparent"),
        panel.border = element_rect(color = "black", fill = NA, linewidth = 1),
        plot.title = element_text(hjust = 0.5, size = 20))+
  labs(title = "Parking Violations by NYC Precinct")

