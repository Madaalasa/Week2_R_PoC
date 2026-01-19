install.packages("readxl")
install.packages("tinytex")
library(ggplot2)
library(data.table)
library(dplyr)
library(readxl)
library(plotly)
library(tinytex)
getwd()

#1.	Create data frame "dfCountries", load countries population file in it.
dfCountries <- read.csv("R/Data_Sets/Population_dataset/Countries Population.csv")
summary(dfCountries)

#2.	Sort countries according to their population in ascending and descending order
colnames(dfCountries)[colnames(dfCountries) == "Total.Population.2017"] <- "Total_Population_2017"
colnames(dfCountries)[colnames(dfCountries) == "Country.Name"] <- "Country_Name"
colnames(dfCountries)[colnames(dfCountries) == "Country.Code"] <- "Country_Code"

asecend_order = arrange(dfCountries, Total_Population_2017)
asecend_order

desecend_order = arrange(dfCountries, desc(Total_Population_2017))
desecend_order

#3.	A vector of countries with population more than 10000000
Population_gt_10000000 = as.vector(filter(dfCountries,Total_Population_2017 > 10000000)[,1])
Population_gt_10000000
class(Population_gt_10000000)


#4.	Create a dataframe "dfBigAndSmall" that has countries with population greater than 10M and less than 2M.
dfBigAndSmall = filter(dfCountries,Total_Population_2017 > 10000000 | Total_Population_2017 < 2000000)
dfBigAndSmall
class(dfBigAndSmall)

#5.	Create levels of income group from dataset "Countries region mapping" levels: Low, Lower mid, Upper mid, High
Countries_Region_Mapping <- read_excel("R/Data_Sets/Population_dataset/Countries Region Mapping.xlsx")
Countries_Region_Mapping
Levels_of_income = factor(Countries_Region_Mapping$IncomeGroup)
Levels_of_income

#6.	Merge the 3 datasets attached into 1 dataframe : "dfCountryMaster"
Countries_indicate <- read.csv("R/Data_Sets/Population_dataset/Countries Indicators.csv")
Countries_indicate

colnames(Countries_indicate)[colnames(Countries_indicate) == "Country.Code"] <- "Country_Code"

dfCountryMaster= merge(dfCountries,Countries_indicate, by = "Country_Code",all = T)
dfCountryMaster

colnames(Countries_Region_Mapping)[colnames(Countries_Region_Mapping) == "Country.Code"] <- "Country_Code"

dfCountryMaster= merge(dfCountryMaster,Countries_Region_Mapping, by = "Country_Code",all = T)
dfCountryMaster

names(dfCountryMaster)
dfCountryMaster <- dfCountryMaster %>% select(-c("X.x", "X.1.x", "X.y", "X.1.y"))
dfCountryMaster

#7.	Summarize dfCountryMaster countries by region.
region_summarize = aggregate(dfCountryMaster,by= list(dfCountryMaster$Region),FUN = summary)
region_summarize

#8.	Summarize dfCountryMaster countries by region and income group.
region_income_summary = aggregate(dfCountryMaster,by= list(dfCountryMaster$Region, dfCountryMaster$IncomeGroup),FUN = summary)
region_income_summary

#9.	Summarize dfCountryMaster countries by region. Result to have the following columns in it. 
names(dfCountryMaster)
#9.1.	Number of countries.
Number_of_countries = dfCountryMaster %>%
  group_by(Region) %>%
  summarize(Country_count = n())
Number_of_countries

#9.2.	Total population in millions.
Total_population_mil = dfCountryMaster %>%
  group_by(Region) %>%
  summarize(Total_Population = sum(Total_Population_2017, na.rm = TRUE)/1e6)
Total_population_mil

#9.3.	Average of GDP per capita
dfCountryMaster <- dfCountryMaster %>% mutate(GDP.per.capita.2017 = as.numeric(gsub(",", "", GDP.per.capita.2017)))

Avg_GDP = dfCountryMaster %>%
  group_by(Region) %>%
  summarize(Avg_GDP = mean(as.numeric(GDP.per.capita.2017), na.rm = TRUE))
Avg_GDP

#9.4.	Countries with low income.
Low_Income_group = dfCountryMaster %>%
  group_by(Region) %>%
  summarize(Low_Income = sum(IncomeGroup == "Low income"))
Low_Income_group

#9.5.	Median GDP per capita
dfCountryMaster <- dfCountryMaster %>% mutate(GDP.per.capita.2017 = as.numeric(gsub(",", "", GDP.per.capita.2017)))

median_GDP = dfCountryMaster %>%
  group_by(Region) %>%
  summarize(Median_GDP = median(as.numeric(GDP.per.capita.2017), na.rm = TRUE))
median_GDP

#9.6.	minimum and maximum mortality rate under 5.
min_mortality = dfCountryMaster %>%
  group_by(Region) %>%
  summarize(Min_GDP = min(Under.5.Mortality.Rate.2017, na.rm = TRUE))
min_mortality

max_mortality = dfCountryMaster %>%
  group_by(Region) %>%
  summarize(Max_GDP = max(Under.5.Mortality.Rate.2017, na.rm = TRUE))
max_mortality

#10.	Write the above result in csv.
x = data.frame(Number_of_countries, Total_population_mil[,2], Avg_GDP[,2], Low_Income_group[,2], median_GDP[,2], min_mortality[,2], max_mortality[,2])
x
write.csv(x, "R/Data_Sets/Population_dataset/Region_summary.csv", row.names = TRUE)

Rsummary <- read.csv("R/Data_Sets/Population_dataset/Region_summary.csv")
summary(Rsummary)

#11.	Histogram of gdp per capita
names(dfCountryMaster)

p1 = ggplot(dfCountryMaster, aes(x = GDP.per.capita.2017)) 
p2 = p1 + geom_histogram(color='plum',fill='pink', bins = 30, position = "identity", alpha = 0.6) 
p3 = p2 + xlab("Avg GDP per capita (2017)") + ylab("Country Count") + ggtitle("GDP per capita distribution by Region")
p3
ggsave("GDP_distribution_Histogram.png", p3, width = 12, height = 6)


#12.	Plot of income group by region.
p1 <- ggplot(dfCountryMaster, aes(x = IncomeGroup)) 
p2 = p1 + geom_bar(aes(fill = Region), position = "dodge") 
p3 = p2 + xlab("Low Income Status") + ylab("Country Count") + ggtitle("Income group vs Countries by Region") 
ggplotly(p3)
ggsave("Incomegroup_Barplot.png", p3, width = 15, height = 6)
p3

#13.	Plot of mortality rate under 5 by region
p1 = ggplot(dfCountryMaster,aes(x=Under.5.Mortality.Rate.2017,y=Region))
p2 = p1 + geom_boxplot(aes(fill=Region))+theme_bw()
p3 = p2 + xlab("Mortality Rate(2017)")+ylab("Region")+ggtitle("Mortality Rate accross Region")
ggsave("MortalityRate_Boxplot.png", p3, width = 10, height = 6)
p3

#14.	Scatter plot of mortality rate under 5 against GDP per capita.
pl = ggplot(dfCountryMaster,aes(x=Under.5.Mortality.Rate.2017,y=GDP.per.capita.2017))
p2 = pl+geom_point(aes(color=Region),size = 2)+ggtitle("Mortality vs GDP in Region color")
ggsave("MortalityRate_vs_GDP_Scatterplot.png", p2, width = 10, height = 6)
p2

#15.	Plot of mortality rate under 5 against GDP and region.
pl = ggplot(dfCountryMaster,aes(x=Under.5.Mortality.Rate.2017,y=Region, color=Region))
p2 = pl+geom_jitter(height = 0.2,size = 2)+ggtitle("Mortality vs Region")
ggsave("MortalityRate_vs_Region_Scatterplot.png", p2, width = 10, height = 6)
p2
