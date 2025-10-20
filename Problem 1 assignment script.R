#R Project Assignment 1

# Loading the libraries
library(readxl)
library(ggplot2)
library(tidyverse)
library(openxlsx)

# a) Open the Data in R 

Health_data <- read_excel("Hospital_Medical_Consultations.xlsx")

#View data
View(Health_data)

# b) Define two new variables (Year and Month) to specify the year and month of each observation.

Health_data <- Health_data |>
  mutate(
    Year = substr(Período, 1, 4),   
    month_num = substr(Período, 6, 7), 
    Month = case_when(
      month_num == "01" ~ "January",
      month_num == "02" ~ "February",
      month_num == "03" ~ "March",
      month_num == "04" ~ "April",
      month_num == "05" ~ "May",
      month_num == "06" ~ "June",
      month_num == "07" ~ "July",
      month_num == "08" ~ "August",
      month_num == "09" ~ "September",
      month_num == "10" ~ "October",
      month_num == "11" ~ "November",
      month_num == "12" ~ "December",
      TRUE ~ NA_character_
    )
  )

# Deleting unwanted variables
Health_data <- select (Health_data,-"month_num")

# c)Rename the variables to more intuitive names of your choice
Health_data <- Health_data |>
  rename(
    Date = Período,
    Region = Região,
    Institution = Instituição,
    Geographic_location = Localização_Geográfica,
    Total_Medical_Consultations = Nº_Consultas_Médicas_Total,
    Number_of_first_consultations = Nº_Primeiras_Consultas,
    Number_of_Subsequent_consultations =Nº_Consultas_Subsequentes
    
  )

# d)Remove the "Geographic location" variable.

Health_data <- select (Health_data, -"Geographic_location")

# e)Define a new data frame containing only records for the month of December from 2017 to 2023

Health_data_december <- Health_data |>
  filter(Month == "December" & Year >= 2017 & Year <= 2023)

# View Heath_data_december
View(Health_data_december)

# f) Create other variables that you consider relevant for the database you chose

Health_data <- Health_data |> 
  mutate( First_consultations_percentage = Health_data$Number_of_first_consultations/Health_data$Total_Medical_Consultations * 100,
          Subsequent_consultations_percentage = Health_data$Number_of_Subsequent_consultations/Health_data$Total_Medical_Consultations * 100
          )
    
# g)  For a variable of your choice, calculate the mean, standard deviation, and median separately for the years 2021 and 2023.

s_2021 <- Health_data|> filter(Year == 2021) |> summarise(
  Mean = mean(Total_Medical_Consultations, na.rm = TRUE),
  SD = sd(Total_Medical_Consultations, na.rm = TRUE),
  Median = median(Total_Medical_Consultations, na.rm = TRUE)
)

s_2023 <- Health_data |> filter(Year == 2023) |> summarise(
  Mean = mean(Total_Medical_Consultations, na.rm = TRUE),
  SD = sd(Total_Medical_Consultations, na.rm = TRUE),
  Median = median(Total_Medical_Consultations, na.rm = TRUE)
)

# View stats 2021 & 2023
View(s_2021)
View(s_2023)

# h) Create a table showing the mean and standard deviation (for a variable of your choice) for the year 2022, broken down by health region.

s_2022 <- Health_data |> filter(Year == 2022) |>
  group_by(Region) |>
  summarise(
    Mean = mean(Number_of_first_consultations, na.rm = TRUE),
    SD = sd(Number_of_first_consultations, na.rm = TRUE)
  )

# View the table showing the stats for 2022 grouped by region
View(s_2022)

# i)  For an institution of your choice, create a graph illustrating its evolution from 2017 to 2023, also for a variable of your choice. 
 # Filter data for institution
Health_institution <- Health_data |> 
  filter (Health_data$Institution == "Centro Hospitalar Universitário Cova da Beira, EPE"& !is.na(Total_Medical_Consultations)
          & Year >= 2017 & Year <= 2023)


graph1 <- ggplot(Health_institution, aes(x = Year,y = Number_of_Subsequent_consultations)) +
  geom_bar(stat = "identity", color = "blue") +
  labs(title = paste("Subsequent_Consultations -", "Centro Hospitalar Universitário Cova da Beira, EPE"),
       x = "Date", y = "Consultations") +
  theme_minimal()

print(graph1)

# i. Save graph as PDF
pdf("Subsequent_Medical_consultations_graph.pdf")
print(graph1)
dev.off()

# j. Save the constructed dataframe as an Excel file, with a name of your choice. 
write.xlsx(Health_data_december, "Health_data_december.xlsx")
write.xlsx(Health_data, "New_Health_data.xlsx")

