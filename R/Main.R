library(tidyverse)
library(outbreaks)
library(incidence2)
library(epiparameter)
library(cfr)

rawdata <- outbreaks::ebola_sierraleone_2014

# Count missing values in each column 
totalmissing <- colSums(is.na(rawdata))

# Turn that into a percentage and arrange by the rows with the most missing values
missing_summary <- data.frame(Name=names(totalmissing), Percentage=round((totalmissing / nrow(rawdata)) *100))
arrange(missing_summary, desc(Percentage))

#Check if the missing genders and age are a problem with a certain district
districtsummary <-rawdata %>%
  group_by(district) %>%
    summarise(missing_sex_values = sum(is.na(sex)), total_cases=n(), percentage_missing_sex = (missing_sex_values / total_cases)*100 ,missing_age_values = sum(is.na(age)), percentage_missing_age = (missing_age_values/total_cases)*100)
arrange(districtsummary, desc(percentage_missing_sex))
arrange(districtsummary, desc(percentage_missing_age))


# Convert the data a long pivot to allow for plotting of both at once
longdata <- pivot_longer(districtsummary, cols = c(percentage_missing_sex,percentage_missing_age),
                           names_to="Type_of_Data", values_to = "Percentage")

# Creates a graph displaying the data
ggplot(longdata, aes(x=district, y=Percentage, fill=Type_of_Data))+
  geom_col(position = "dodge")+
  labs(title="Percentage of Missing data across Districts", x="District Name", y="Percentage of missing Data",)+
  scale_fill_discrete(labels = c("percentage_missing_age" = "Percentage Missing Age", "percentage_missing_sex" = "Percentage Missing Sex"))+
  coord_flip()+
  theme_minimal()

