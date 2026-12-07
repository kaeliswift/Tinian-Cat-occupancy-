#Ungulate Report created by Celine Boillat 07/02/2025............................

ung.dat <- read.csv(file = "UngulateData.csv")

library(dplyr)
#install.packages("tidyverse")
library(tidyverse) #beware of conflict with filter in dplyr!!
#install.packages("tidyr")
library(tidyr)
#install.packages("lubridate")
library(lubridate)
#install.packages("ggplot2")

unique(ung.dat$Animal_1)
length(unique(ung.dat$Site)) #17 sites with ungs
cow.dat <- filter(ung.dat, ung.dat$Animal_1 == "Cow")
length(unique(cow.dat$Site)) #15 sites with cows
deer.dat <- filter(ung.dat, ung.dat$Animal_1 == "Deer")
length(unique(deer.dat$Site)) #3 sites with deer 
#H6 has both cow & deer


tuniquetable(ung.dat$Animal_1) #17582 Cows and 146 Deer

range(ung.dat$Count_of_animal_1) #1 to 15 animals

#Formatting DateTime
typeof(ung.dat$DateTime)


#Reformatting DateTime
DateTime = as.POSIXct(ung.dat$DateTime, format = "%m/%d/%y %H:%M", tz = "Pacific/Guam")
ung.dat$DateTime <- DateTime
typeof(ung.dat$DateTime)

rm(list = c("DateTime"))


#trying freq matrix (no individual captures) .............................................................
week.dat <- ung.dat %>%
  mutate(week_start = floor_date(DateTime, unit = "week", week_start = 1),
         week_end = week_start + days(6),
         week_range = paste(format(week_start, "%m/%d/%y"), "to", format(week_end, "%m/%d/%y")))
frequency_matrix <- week.dat %>%
  count(Animal_1, Site, week_range) %>%
  pivot_wider(
    names_from = week_range,
    values_from = n,
    values_fill = 0
  )


#adding total count across dates
frequency_matrix <- frequency_matrix %>%
  mutate(Total = rowSums(across(where(is.numeric))))



##Unique individual capture events.................................................

cap.dat <- ung.dat
typeof(cap.dat$DateTime) #good

caps <- c() #empty capture vector
caps[1] <- 1 #1st capture

#SARAH CODE/NOTES:
#'  Giant for loop to run through the rest of the data set
#'  1. If camera site is diff from previous row then give unique value. If not   #’  then...
#'  2. If species detected is diff from previous row at same site then give unique #’  value. If not then...
#'  3. If DateTime is >30 min from previous DateTime at same site for same species #’  then give unique value. If not then...
#'  4. Capture value is the same as that in the previous row
for (i in 2:nrow(cap.dat)){
  if (cap.dat$Site[i-1] != cap.dat$Site[i]) caps[i] = i
  else (if (cap.dat$Animal_1[i-1] != cap.dat$Animal_1[i]) caps[i] = i
        else(if (cap.dat$Count_of_animal_1[i-1] != cap.dat$Count_of_animal_1[i]) caps[i]=i
        else (if (difftime(cap.dat$DateTime[i], cap.dat$DateTime[i-1], units =
                           c("mins")) > 30) caps[i] = i
              else caps[i] = caps[i-1])))} 

Captures <- as.factor(caps)
cap.dat <- cbind(as.data.frame(cap.dat), Captures)
length(unique(cap.dat$Captures))

uniq.cap <- cap.dat %>%
  distinct(Captures, .keep_all = TRUE)

mean.cows <- uniq.cap %>%
  filter(Animal_1 == "Cow")

range(mean.cows$Count_of_animal_1)  #1 to 15
mean(mean.cows$Count_of_animal_1) #4
sd(mean.cows$Count_of_animal_1) #2.64 make 3?
sum(mean.cows$Count_of_animal_1) #12,350 cows observed
site.cows <- mean.cows %>%
  group_by(Site) %>%
  mutate(Total_SiteCow = sum(Count_of_animal_1)) #1 to 11,633 observed per site 
summary(site.cows) #G31 had the 11,633 
mean(site.cows$Total_SiteCow) #9,827
range(site.cows$Total_SiteCow) #1 to 11,633
sd(site.cows$Total_SiteCow) #4, 184

mean.deer <- uniq.cap %>%
  filter(Animal_1 == "Deer")

range(mean.deer$Count_of_animal_1)  #1 to 2
mean(mean.deer$Count_of_animal_1) #1
sd(mean.deer$Count_of_animal_1) #0.45 
sum(mean.deer$Count_of_animal_1) #6 deer 

max.dat <- cap.dat %>%
  select(Site, Animal_1, Count_of_animal_1) 

max.dat <- cap.dat %>%
  group_by(Site) %>%
  mutate(Maximum_Count = max(Count_of_animal_1))
max.dat <- max.dat %>%
  select(Site, Animal_1, Maximum_Count)

max.dat <- max.dat %>% 
  group_by(Animal_1) %>%
  distinct(Site, Maximum_Count) #gives you the maximum species observed at a capture event!!! ~~~~~~~~~~~~~~~~~~~~


#write csv for cows & deer.........................................
#max.dat %>%
  #filter(Animal_1 == "Cow") %>% 
  #select(Animal_1,Site, Maximum_Count) %>%
  #write.csv(file = "Max_Cow_Captures.csv")

#max.dat %>%
  #filter(Animal_1 == "Deer") %>% 
  #select(Animal_1,Site, Maximum_Count) %>%
  #write.csv(file = "Max_Deer_Captures.csv")


#frequency matrix for unique capture events ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

uniq.cap <- uniq.cap %>%
  mutate(week_start = floor_date(DateTime, unit = "week", week_start = 1),
         week_end = week_start + days(6),
         week_range = paste(format(week_start, "%m/%d/%y"), "to", format(week_end, "%m/%d/%y")))

cap_frequency_matrix <- uniq.cap %>%
  count(Animal_1, Site, week_range) %>%
  pivot_wider(names_from = week_range,
    values_from = n,
    values_fill = 0)


#adding total count across dates
cap_frequency_matrix <- cap_frequency_matrix %>%
  mutate(Total = rowSums(across(where(is.numeric)))) #gives you the number of species observed at a camera over deploy period!!!~~~~~~~~~~~~~~~~~~~~~~~~


cap_frequency_matrix <- cap_frequency_matrix %>% 
  rename(Species = Animal_1, Total_Detections = Total)



#write csv for cows & deer
cap_frequency_matrix %>%
  filter(Species == "Cow") %>% 
  write.csv(file = "Total_Cow_Captures.csv")

cap_frequency_matrix %>%
  filter(Species == "Deer") %>% 
  select(1:7,13) %>%
  write.csv(file = "Total_Deer_Captures.csv")

#Looking at the count of study weeks.....................................................................................


#Time of day deer were captured...............................................................................

deer.cap <- uniq.cap %>%
  filter(Animal_1 == "Deer") %>%
  select(Site, DateTime, Count_of_animal_1, RelativePath, File)

write.csv(deer.cap, file = "Unique_Deer_Captures.csv")

#Distance from MLAs.............................................................
mla.dat <- read.csv(file="Distance_from_leasebacks_m.csv", header = T)

range(mla.dat$NEAR_DIST) #0.000 to 1250.295 m
mean(mla.dat$NEAR_DIST) #319.4562
sd(mla.dat$NEAR_DIST) #374.1963
mla.dat %>% filter(NEAR_DIST > 0)

#Freq matrix for cows outside MLA and deer................................................
zero.dat <- filter(mla.dat, mla.dat$NEAR_DIST == 0)
unique(zero.dat$Total_Cow_Captures_csv_Site)

cow_matrix <- cap_frequency_matrix %>% 
  filter(Species == "Cow") %>%
  
mla_matrix <- cap_frequency_matrix %>% 
  filter(Site != "G31" & Site != "H3" 
         & Site != "J7" & Site != "K7"& Site != "L6")

deer_matrix <- cap_frequency_matrix %>% 
  filter(Species == "Deer")

deer_matrix <- deer_matrix[,c(1:7,13)]




#time analysis plots...........................................................................
library(ggplot2)


uniq.cap$Hour <- hour(uniq.cap$DateTime)


  
#time plot for deer
deer.hours <- uniq.cap %>%
  filter(Animal_1 == "Deer")
ggplot(deer.hours, aes(x = Hour)) +
  geom_histogram(binwidth = 1, fill = "steelblue", color = "darkblue") + 
  scale_x_continuous(limits = c(0, 23)) +
  labs(title = "Deer Activity During the Day",
       x = "Hour of Day",
       y = "Number of Detections") +
  theme_minimal()

ggplot(deer.hours, aes(x=Hour)) + 
  geom_density(fill = "lightblue", alpha = 0.6) +
  scale_x_continuous(limits = c(0, 23)) +
  labs(title = "Deer Density Through the Day",
       x = "Hour of Day",
       y = "Density") +
  theme_minimal()

#time plot for cows
cow.hours <- uniq.cap %>%
  filter(Animal_1 == "Cow")
ggplot(cow.hours, aes(x = Hour)) +
  geom_histogram(binwidth = 1, fill = "forestgreen", color = "darkgreen") + 
  scale_x_continuous(breaks = 0:23) +
  labs(title = "Cow Activity During the Day",
       x = "Hour of Day",
       y = "Number of Detections")  +
  theme_minimal()

ggplot(cow.hours, aes(x=Hour)) + 
  geom_density(fill = "lightgreen", alpha = 0.6) +
  scale_x_continuous(breaks = 0:23) +
  labs(title = "Cow Density Through the Day",
       x = "Hour of Day",
       y = "Density") +
  theme_minimal()


#..............................................
install.packages("sf")
library(sf)

read_sf("tinian_release.shp") #did not work

habitat_types <- read.csv(file = "Camera_MASTER.csv", header =T)
habitat_types <- rename(habitat_types, Site = Site.name)
habitat_caps <- left_join(uniq.cap,habitat_types, by = "Site")
unique(habitat_caps$Habitat)

habitat_cows <- habitat_caps %>% 
  group_by(Site) %>%
  filter(Animal_1 == "Cow")

habitat_sites <- habitat_cows[,c(12,26)]
habitat.cows <- distinct(habitat_sites)


