library("tidyverse")
library("ggplot2")
library("ggrepel")
library("ggcorrplot")
library("DT")
library(dplyr)
library(skimr)
library(naniar) 

# loading COVID-19_cases_plus_census dataset
required_columns <- c(
  "county_fips_code", "county_name", "state", "state_fips_code", "geo_id", "date",
  "total_pop", "male_pop", "female_pop", "median_age", "white_pop", "black_pop",
  "asian_pop", "hispanic_pop", "amerindian_pop", "other_race_pop", "deaths",
  "two_or_more_races_pop", "not_hispanic_pop", "median_income", "income_per_capita",
  "poverty", "gini_index", "median_year_structure_built", "median_rent",
  "owner_occupied_housing_units_median_value", "employed_pop", "unemployed_pop",
  "civilian_labor_force", "income_less_10000", "income_10000_14999",
  "income_15000_19999", "income_20000_24999", "income_25000_29999",
  "income_30000_34999", "income_35000_39999", "income_40000_44999",
  "income_45000_49999", "income_50000_59999", "income_60000_74999",
  "income_75000_99999", "income_100000_124999", "income_125000_149999",
  "income_150000_199999", "income_200000_or_more", "percent_income_spent_on_rent",
  "bachelors_degree_or_higher_25_64", "commuters_by_public_transportation", "confirmed_cases"
)
census_data <- read.csv("C:\\Users\\default.LAPTOP-60DKOJUD\\Desktop\\Data Mining\\COVID-19\\COVID-19\\COVID-19_cases_plus_census.csv")
census_data <- census_data[required_columns]

# loading COVID-19_cases_TX dataset
TX_cases_data <- read.csv("C:\\Users\\default.LAPTOP-60DKOJUD\\Desktop\\Data Mining\\COVID-19\\COVID-19\\COVID-19_cases_TX.csv")

#loading Global_Mobility_Report
Mobility_data <- read.csv("C:\\Users\\default.LAPTOP-60DKOJUD\\Desktop\\Data Mining\\COVID-19\\COVID-19\\Global_Mobility_Report.csv")

# Inspecting census dataset
str(census_data)
glimpse(census_data)

# Inspecting Texas cases dataset
str(TX_cases_data)
glimpse(TX_cases_data)

# Inspecting Mobility Report dataset
str(Mobility_data)
glimpse(Mobility_data)

#### A. Census Dataset summary

# Summary for Numerical Variables
numerical_vars1 <- census_data %>% select_if(is.numeric)
summary(numerical_vars1)

# Getting the names of categorical variables
categorical_vars1 <- census_data %>% select_if(is.character) %>% names()

# Looping through each categorical variable
for (var in categorical_vars1) {
  cat("\nFrequency Table for", var, ":\n")
  freq_table <- table(census_data[[var]], useNA = "ifany") %>% as.data.frame()
  freq_table <- freq_table %>% as_tibble() %>% 
    rename(Category = Var1, Frequency = Freq)
  print(freq_table)
  cat("\n")
}


#### B. covid 19 TX Dataset summary

skim_summary2 <- skim(TX_cases_data)
print(skim_summary2)


# Summary for Numerical Variables
numerical_vars2 <- TX_cases_data %>% select_if(is.numeric)
summary(numerical_vars2)


# Getting the names of categorical variables
categorical_vars2 <- TX_cases_data %>% select_if(is.character) %>% names()

# Looping through each categorical variable
for (var in categorical_vars2) {
  cat("\nFrequency Table for", var, ":\n")
  freq_table <- table(TX_cases_data[[var]], useNA = "ifany") %>% as.data.frame()
  freq_table <- freq_table %>% as_tibble() %>% 
    rename(Category = Var1, Frequency = Freq)
  print(freq_table)
  cat("\n")
}


#### C. Mobility Report Dataset summary

skim_summary3 <- skim(Mobility_data)
print(skim_summary3)


# Summary for Numerical Variables
numerical_vars3 <- Mobility_data %>% select_if(is.numeric)
summary(numerical_vars3)


# Getting the names of categorical variables
categorical_vars3 <- Mobility_data %>% select_if(is.character) %>% names()

# Looping through each categorical variable
for (var in categorical_vars3) {
  cat("\nFrequency Table for", var, ":\n")
  freq_table <- table(Mobility_data[[var]], useNA = "ifany") %>% as.data.frame()
  freq_table <- freq_table %>% as_tibble() %>% 
    rename(Category = Var1, Frequency = Freq)
  print(freq_table)
  cat("\n")
}



### 3. Data Quality
#### 3.1 Missing Values

# Function to create a table of missing values
create_missing_values_table <- function(data, dataset_name) {
  missing_values <- colSums(is.na(data))
  missing_table <- tibble(
    Feature = names(missing_values),
    MissingValues = missing_values
  )
  
  # Print the table using DT for interactivity
  datatable(missing_table, caption = paste("Missing Values -", dataset_name), options = list(pageLength = 10))
}

# Function to handle missing values
handle_missing_values <- function(data, threshold = 0.5) {
  # Calculate the percentage of missing data
  missing_percent <- colMeans(is.na(data))
  
  # Identify columns to remove based on threshold
  cols_to_remove <- names(missing_percent[missing_percent > threshold])
  
  # Remove columns with more than threshold% missing values
  if (length(cols_to_remove) > 0) {
    cat("Removing columns with more than", threshold * 100, "% missing values:\n")
    print(cols_to_remove)
    data <- data %>% select(-all_of(cols_to_remove))
  } else {
    cat("No columns exceed the missingness threshold.\n")
  }
  
  return(data)
}

# Function to summarize missing values in a dataset
missing_summary <- function(dataset) {
  missing_data <- colSums(is.na(dataset))
  missing_data_tibble <- tibble(Column = names(missing_data), MissingValues = missing_data)
  return(missing_data_tibble)
}

# Create missing values tables for each dataset
create_missing_values_table(census_data, "Census Dataset")
create_missing_values_table(TX_cases_data, "TX Cases Dataset")
create_missing_values_table(Mobility_data, "Mobility Dataset")

# Remove columns with more than 50% missing values and print cleaned dataset summaries
dataset1_clean <- handle_missing_values(census_data, threshold = 0.5)
missing_summary(dataset1_clean)

dataset2_clean <- handle_missing_values(TX_cases_data, threshold = 0.5)
missing_summary(dataset2_clean)

dataset3_clean <- handle_missing_values(Mobility_data, threshold = 0.5)
missing_summary(dataset3_clean)





### 3.2 Remove Duplicate Data

# Function to remove duplicates
remove_duplicates <- function(data) {
  initial_rows <- nrow(data)
  data_clean <- data %>% distinct()
  final_rows <- nrow(data_clean)
  
  cat("Removed", initial_rows - final_rows, "duplicate rows.\n")
  return(data_clean)
}

# Function to create a table of duplicate value counts
create_duplicate_values_table <- function(data, dataset_name) {
  duplicate_counts <- sapply(data, function(col) sum(duplicated(col)))
  duplicate_table <- tibble(
    Feature = names(duplicate_counts),
    DuplicateValues = duplicate_counts
  )
  
  # Print the table using DT for interactivity
  datatable(duplicate_table, caption = paste("Duplicate Values -", dataset_name), options = list(pageLength = 10))
}

# Remove duplicates and create duplicate value tables
dataset1_clean <- remove_duplicates(dataset1_clean)
create_duplicate_values_table(dataset1_clean, "Census Dataset (Cleaned)")

dataset2_clean <- remove_duplicates(dataset2_clean)
create_duplicate_values_table(dataset2_clean, "TX Cases Dataset (Cleaned)")

dataset3_clean <- remove_duplicates(dataset3_clean)
create_duplicate_values_table(dataset3_clean, "Mobility Dataset (Cleaned)")




### 3.3 Handling Outliers

# Function to cap outliers
cap_outliers <- function(x, lower_p = 0.01, upper_p = 0.99) {
  if (is.numeric(x)) {
    quantiles <- quantile(x, probs = c(lower_p, upper_p), na.rm = TRUE)
    x <- ifelse(x < quantiles[1], quantiles[1],
                ifelse(x > quantiles[2], quantiles[2], x))
  }
  return(x)
}

# Function to count outliers
count_outliers <- function(x, lower_p = 0.01, upper_p = 0.99) {
  if (is.numeric(x)) {
    quantiles <- quantile(x, probs = c(lower_p, upper_p), na.rm = TRUE)
    outliers <- sum(x < quantiles[1] | x > quantiles[2], na.rm = TRUE)
  } else {
    outliers <- NA  # Non-numeric columns have no outliers
  }
  return(outliers)
}

# Function to create a table of outlier counts
create_outlier_counts_table <- function(data, dataset_name) {
  outlier_counts <- sapply(data, function(col) count_outliers(col, 0.01, 0.99))
  outlier_table <- tibble(
    Feature = names(outlier_counts),
    Outliers = outlier_counts
  )
  
  # Print the table using DT for interactivity
  print(datatable(outlier_table, caption = paste("Outlier Counts -", dataset_name), options = list(pageLength = 10)))
}

# List of datasets and their names
datasets <- list(dataset1_clean, dataset2_clean, dataset3_clean)
dataset_names <- c("Census Dataset", "TX Cases Dataset", "Mobility Dataset")

# Loop through each dataset and apply capping
for (i in seq_along(datasets)) {
  cat("Capping outliers in", dataset_names[i], "...\n")
  
  # Identify numerical columns
  numerical_cols <- datasets[[i]] %>% select(where(is.numeric)) %>% names()
  
  # Apply capping to numerical columns
  datasets[[i]] <- datasets[[i]] %>%
    mutate(across(all_of(numerical_cols), ~ cap_outliers(.x, 0.01, 0.99)))
  
  cat("Outliers capped for", dataset_names[i], "\n\n")
  
  # Create outlier counts table
  create_outlier_counts_table(datasets[[i]], dataset_names[i])
}

# Overwrite the original datasets with the cleaned data
dataset1 <- datasets[[1]]
dataset2 <- datasets[[2]]
dataset3 <- datasets[[3]]

names(census_data)



### 3. Calculate Statistics for Each numeric variables in Dataset

# Load necessary libraries
library(dplyr)

# Function to calculate statistics and provide descriptions
calculate_statistics <- function(data, dataset_name) {
  # Select only numeric columns from the dataset
  numeric_data <- data %>% select(where(is.numeric))
  
  # Check if there are any numeric columns to analyze
  if (ncol(numeric_data) == 0) {
    cat("No numeric columns found in", dataset_name, "\n")
    return(NULL)
  }
  
  # Define a function to compute statistics for each numeric variable
  stats_list <- lapply(names(numeric_data), function(var) {
    mean_val <- mean(numeric_data[[var]], na.rm = TRUE)
    median_val <- median(numeric_data[[var]], na.rm = TRUE)
    variance_val <- var(numeric_data[[var]], na.rm = TRUE)
    range_val <- range(numeric_data[[var]], na.rm = TRUE)
    mode_val <- as.numeric(names(sort(table(numeric_data[[var]]), decreasing = TRUE)[1]))
    
    # Combine the statistics into a named vector
    c(Mean = mean_val, Median = median_val, Variance = variance_val, 
      Range = paste(range_val, collapse = " to "), Mode = mode_val)
  })
  
  # Convert list to data frame
  stats_df <- as.data.frame(do.call(rbind, stats_list), stringsAsFactors = FALSE)
  stats_df <- cbind(Variable = names(numeric_data), stats_df)
  
  # Print statistics
  cat("\nStatistics for", dataset_name, "\n")
  print(stats_df)
  
  # Descriptive Comments
  for (var in names(numeric_data)) {
    cat("\nVariable:", var, "\n")
    cat("Mean:", mean(numeric_data[[var]], na.rm = TRUE), "\n")
    cat("Median:", median(numeric_data[[var]], na.rm = TRUE), "\n")
    cat("Variance:", var(numeric_data[[var]], na.rm = TRUE), "\n")
    cat("Range:", range(numeric_data[[var]], na.rm = TRUE), "\n")
    cat("Mode:", as.numeric(names(sort(table(numeric_data[[var]]), decreasing = TRUE)[1])), "\n")
    
    # Add comments based on the variable
    if (var == "total_population") {  # Example variable
      cat("Interesting Insight: The population mean indicates the average size of a county. High variance may suggest a mix of urban and rural areas.\n")
    } else if (var == "median_income") {  # Example variable
      cat("Interesting Insight: The income statistics can reveal economic disparities among counties.\n")
    }
    # Add more specific insights as needed based on your dataset
  }
}


# Analyze each cleaned dataset
calculate_statistics(dataset1, "Dataset 1 (Census Dataset)")
calculate_statistics(dataset2, "Dataset 2 (TX Cases Dataset)")
calculate_statistics(dataset3, "Dataset 3 (Mobility Dataset)")

names(census_data)



### 4.1 COVID-19 Deaths per County in Texas Heat Map

# Load necessary libraries
library(tidyverse)
library(ggplot2)
library(maps)

# Assuming 'Dataset 2' refers to the TX Cases Dataset
data_cases_tx <- dataset1 %>%
  filter(confirmed_cases > 0) %>%
  mutate(deaths_per_case = deaths / confirmed_cases)

data_combined <- data_cases_tx %>%
  group_by(county_name) %>%
  summarize(
    confirmed_cases = sum(confirmed_cases, na.rm = TRUE),  # Sum confirmed cases
    deaths = sum(deaths, na.rm = TRUE),  # Sum deaths
    deaths_per_case = sum(deaths, na.rm = TRUE) / sum(confirmed_cases, na.rm = TRUE)  # Calculate deaths per case
  )

# Load Texas county map data
texas_map <- map_data("county", region = "texas")

# Clean county names in both datasets by converting to lowercase and trimming spaces
data_combined <- data_combined %>%
  mutate(county_name = tolower(trimws(county_name)),
         county_name = str_replace(county_name, " county$", ""))  # Remove " county" suffix

texas_map <- texas_map %>%
  mutate(subregion = tolower(trimws(subregion)),
         subregion = str_replace(subregion, " county$", ""))  # Remove " county" suffix

# Check for common naming differences like "Saint" vs. "St." and fix
data_combined <- data_combined %>%
  mutate(county_name = str_replace_all(county_name, "saint", "st"))

# Re-join the Texas map data with the COVID dataset by county name after cleaning
map_data <- texas_map %>%
  left_join(data_combined, by = c("subregion" = "county_name"))

# Check if deaths_per_case has NAs after the join
summary(map_data$deaths_per_case)

county_max_deaths <- data_combined %>%
  filter(!is.na(deaths)) %>%
  arrange(desc(deaths))

# Print the county name with the max deaths in descending order
county_max_deaths %>% select(county_name, deaths)

# Visualize the heat map with high and low distinction (counties with NA will be colored in grey)
ggplot(map_data, aes(long, lat, group = group, fill = deaths_per_case)) +
  geom_polygon(color = "black") +
  coord_fixed(1.3) +
  labs(title = "COVID-19 Deaths per County in Texas", 
       fill = "Deaths per County") +
  theme_void() +
  scale_fill_gradient(low = "yellow", high = "blue", na.value = "grey", 
                      limits = c(0, max(map_data$deaths_per_case, na.rm = TRUE)),
                      breaks = c(0, max(map_data$deaths_per_case, na.rm = TRUE) / 2, 
                                 max(map_data$deaths_per_case, na.rm = TRUE)),
                      labels = c("Low", "Medium", "High")) +
  theme(legend.position = "right")





### 4.2 Texas Population Heat Map
# Load necessary libraries
library(tidyverse)
library(ggplot2)
library(maps)

# Assuming 'Dataset 2' refers to the TX Cases Dataset
data_tx <- dataset1 %>%
  filter(state == "TX") %>%
  select(county_name, total_pop) %>%
  arrange(desc(total_pop))

# Get Texas county map data
texas_map <- map_data("county", region = "texas")

# Clean county names in both datasets by converting to lowercase and trimming spaces
data_tx <- data_tx %>%
  mutate(county_name = tolower(trimws(county_name)),
         county_name = str_replace(county_name, " county$", ""))  # Remove " county" suffix

texas_map <- texas_map %>%
  mutate(subregion = tolower(trimws(subregion)),
         subregion = str_replace(subregion, " county$", ""))  # Remove " county" suffix

# Check for common naming differences like "Saint" vs. "St." and fix
data_tx <- data_tx %>%
  mutate(county_name = str_replace_all(county_name, "saint", "st"))

# Re-join the Texas map data with the COVID dataset by county name after cleaning
map_data <- texas_map %>%
  left_join(data_tx, by = c("subregion" = "county_name"))

# Summarize the total population
summary(map_data$total_pop)

# Visualize the heat map with high and low distinction (counties with NA will be colored in grey)
ggplot(map_data, aes(long, lat, group = group, fill = total_pop/1000)) +
  geom_polygon(color = "black") +
  coord_fixed(1.3) +
  labs(title = "Total Population by County in Texas", 
       fill = "Total Population per 1000") +
  theme_void() +
  scale_fill_gradient(low = "yellow", high = "blue", na.value = "grey")


### 4.3 Median Income Map

median_income_data <- dataset1 %>%
  filter(state == "TX") %>%
  select(county_name, median_income) %>%
  mutate(county_name = tolower(trimws(county_name)),
         county_name = str_replace(county_name, " county$", ""),
         county_name = str_replace_all(county_name, "saint", "st"))

# Load Texas county map data
texas_map <- map_data("county", region = "texas") %>%
  mutate(subregion = tolower(trimws(subregion)),
         subregion = str_replace(subregion, " county$", ""))

# Re-join the Texas map data with the median income data by county name
map_data_income <- texas_map %>%
  left_join(median_income_data, by = c("subregion" = "county_name"))

# Create the map with median income as color
ggplot(map_data_income, aes(long, lat, group = group)) +
  geom_polygon(aes(fill = median_income), color = "white") +
  scale_fill_gradient(low = "yellow", high = "blue", na.value = "gray") +
  labs(title = "Map of Texas: Median Income", fill = "Median Income") +
  theme_minimal()




### 4.4 Relationships and Correlation for Texas Data

install.packages("corrplot")

# Load necessary libraries
library(tidyverse)
library(corrplot)

# Assuming 'Dataset 2' refers to the TX Cases Dataset, adjust the code to reference it directly.
texas_data <- dataset1 %>%
  filter(state == "TX") %>%
  mutate(
    # Remove commas or non-numeric characters before conversion
    population = as.numeric(gsub(",", "", total_pop)),
    deaths = as.numeric(gsub(",", "", deaths)),
    median_income = as.numeric(gsub("[^0-9]", "", median_income)),
    income_per_capita = as.numeric(gsub("[^0-9]", "", income_per_capita)),
    percent_income_spent_on_rent = as.numeric(gsub("[^0-9.]", "", percent_income_spent_on_rent)),
    
    # Calculating deaths and cases per 1000 population
    deaths_per_1000 = deaths / (total_pop / 1000),
    cases_per_1000 = confirmed_cases / (total_pop / 1000)
  ) %>%
  # Select the relevant numeric columns for the correlation matrix
  select(total_pop, median_income, deaths_per_1000, cases_per_1000, income_per_capita, percent_income_spent_on_rent)


# Check if all columns are now numeric
print(sapply(texas_data, is.numeric))

# Create the correlation matrix
cor_matrix <- cor(texas_data, use = "complete.obs")

# Plot the correlation matrix
corrplot(cor_matrix, method = "color", type = "lower", order = "hclust",
         tl.col = "black", tl.srt = 45,
         addCoef.col = "black",  # Show correlation coefficients
         number.cex = .7,        # Control size of the coefficients
         title = "Correlation Matrix of COVID-19 Data and Census Attributes")


### 4.4 Correlation Between Deaths and Median Income 

# Assuming 'Dataset 2' is the TX Cases Dataset
texas_data <- census_data%>%
  filter(state == "TX") %>%
  mutate(
    population = as.numeric(gsub(",", "", total_pop)),
    deaths = as.numeric(gsub(",", "", deaths)),
    median_income = as.numeric(gsub("[^0-9]", "", median_income)),
    deaths_per_1000 = deaths / (total_pop / 1000)
  ) %>%
  filter(!is.na(deaths_per_1000) & !is.na(median_income))

# Correlation between deaths per 1000 and median income
correlation <- cor(texas_data$deaths_per_1000, texas_data$median_income, use = "complete.obs")
print(paste("Correlation between Deaths per 1000 and Median Income: ", correlation))

# Grouped averages by county
grouped_averages <- texas_data %>%
  group_by(county_name) %>%
  summarize(
    avg_deaths_per_1000 = mean(deaths_per_1000, na.rm = TRUE),
    avg_median_income = mean(median_income, na.rm = TRUE)
  )
print(grouped_averages)



# Plotting
ggplot(texas_data, aes(x = factor(county_name), y = deaths_per_1000)) + 
  geom_boxplot() +
  labs(title = "Deaths per 1000 by County in Texas", x = "County", y = "Deaths per 1000") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 90, hjust = 1))

ggplot(texas_data, aes(x = median_income, y = deaths_per_1000)) +
  geom_point(alpha = 0.6, color = "blue") +
  geom_smooth(method = "lm", se = TRUE, color = "yellow", linetype = "solid") +
  labs(title = "Scatter Plot: Deaths per 1000 vs Median Income in Texas",
       x = "Median Income", y = "Deaths per 1000") +
  theme_minimal()








## 3. Data Preparation
### 3.1 Integrated Dataset

library(dplyr)

# Select required columns from each dataset
census_data <- dataset1 %>%
  select(county_name = county_name,
         total_pop = total_pop,
         median_income = median_income)

covid_cases_data <- dataset2 %>%
  select(county_name = county_name,
         date_reported = date,    
         total_cases = confirmed_cases,
         total_deaths = deaths)

mobility_data <- dataset3 %>%
  select(county_name = sub_region_1,  
         retail_and_recreation_percent_change_from_baseline,
         grocery_and_pharmacy_percent_change_from_baseline,
         transit_stations_percent_change_from_baseline,
         workplaces_percent_change_from_baseline)

combined_data <- census_data %>%
  left_join(covid_cases_data, by = "county_name") %>%
  left_join(mobility_data, by = "county_name") %>%
  group_by(county_name) %>%
  summarise(
    total_pop = first(total_pop),  # Use the first entry for population
    median_income = first(median_income),  # Use the first entry for income
    date_reported = max(date_reported, na.rm = TRUE),  # Latest date
    total_cases = sum(total_cases, na.rm = TRUE),  # Total cases
    total_deaths = sum(total_deaths, na.rm = TRUE),  # Total deaths
    retail_and_recreation_percent_change_from_baseline = first(retail_and_recreation_percent_change_from_baseline),
    grocery_and_pharmacy_percent_change_from_baseline = first(grocery_and_pharmacy_percent_change_from_baseline),
    transit_stations_percent_change_from_baseline = first(transit_stations_percent_change_from_baseline),
    workplaces_percent_change_from_baseline = first(workplaces_percent_change_from_baseline)
  )

# Get the first 10 rows for the report
first_10_rows <- combined_data %>% 
  slice(1:10)

# View the first 10 rows
print(first_10_rows)


## 3.2 Data Quality checks for Integrated Data

# Check for missing values
colSums(is.na(combined_data))

# Impute missing values for numeric columns with median or remove rows with excessive missingness
combined_data <- combined_data %>%
  mutate(
    total_pop = ifelse(is.na(total_pop), median(total_pop, na.rm = TRUE), total_pop),
    total_cases = ifelse(is.na(total_cases), median(total_cases, na.rm = TRUE), total_cases),
    total_deaths = ifelse(is.na(total_deaths), median(total_deaths, na.rm = TRUE), total_deaths),
    median_income = ifelse(is.na(median_income), median(median_income, na.rm = TRUE), median_income),
    retail_and_recreation_percent_change_from_baseline = ifelse(is.na(retail_and_recreation_percent_change_from_baseline), 
                                                                median(retail_and_recreation_percent_change_from_baseline, na.rm = TRUE), 
                                                                retail_and_recreation_percent_change_from_baseline)
    # Add other variables if needed
  )


# Detect and handle outliers using the IQR method for population, total_cases, and total_deaths
Q1 <- quantile(combined_data$total_pop, 0.25)
Q3 <- quantile(combined_data$total_pop, 0.75)
IQR <- Q3 - Q1

# Remove rows with extreme outliers (optional)
combined_data <- combined_data %>%
  filter(total_pop >= (Q1 - 1.5 * IQR) & total_pop <= (Q3 + 1.5 * IQR))


# Convert columns to appropriate data types
combined_data <- combined_data %>%
  mutate(
    total_pop = as.numeric(total_pop),
    total_cases = as.numeric(total_cases),
    total_deaths = as.numeric(total_deaths),
    median_income = as.numeric(median_income),
    date_reported = as.Date(date_reported, format="%Y-%m-%d")
  )


# Remove duplicate rows (if any)
combined_data <- combined_data %>%
  distinct()


## 3.3 How Does Population Density Influence COVID-19 Transmission and Mortality Rates Across US Counties?

library(dplyr)
library(ggplot2)

# Assuming you already have `combined_data` as shown
# Add a calculated column for population density (using total_pop as a proxy for density)
# You can skip this if population density is already available

combined_data <- combined_data %>%
  mutate(
    population_density = total_pop  # Proxy for population density
  )


# Scatterplot of Population Density vs Total Cases
ggplot(combined_data, aes(x = total_pop, y = total_cases)) +
  geom_point(alpha = 0.6) +
  geom_smooth(method = "lm", se = FALSE, color = "blue") +
  labs(title = "Population Density vs COVID-19 Total Cases",
       x = "Population Density (Total Population)",
       y = "Total COVID-19 Cases") +
  theme_minimal()



# Scatterplot of Population Density vs Total Deaths
ggplot(combined_data, aes(x = total_pop, y = total_deaths)) +
  geom_point(alpha = 0.6) +
  geom_smooth(method = "lm", se = FALSE, color = "red") +
  labs(title = "Population Density vs COVID-19 Total Deaths",
       x = "Population Density (Total Population)",
       y = "Total COVID-19 Deaths") +
  theme_minimal()


# Step 3: Correlation Analysis
correlation_cases <- cor(combined_data$population_density, combined_data$total_cases, use = "complete.obs")
correlation_deaths <- cor(combined_data$population_density, combined_data$total_deaths, use = "complete.obs")

# Print correlation values
cat("Correlation between Population Density and Total Cases: ", correlation_cases, "\n")
cat("Correlation between Population Density and Total Deaths: ", correlation_deaths, "\n")


# Scatterplot of log-transformed Population Density vs Total Cases
ggplot(combined_data, aes(x = log(total_pop), y = log(total_cases))) +
  geom_point(alpha = 0.6) +
  geom_smooth(method = "lm", se = FALSE, color = "blue") +
  labs(title = "Log-Transformed Population Density vs COVID-19 Total Cases",
       x = "Log of Population Density (Total Population)",
       y = "Log of Total COVID-19 Cases") +
  theme_minimal()




## 3.4 In What Ways Do Mobility Patterns Correlate with COVID-19 Case Growth in High vs. Low Population Density Counties?

library(dplyr)
library(ggplot2)

population_threshold <- median(combined_data$total_pop, na.rm = TRUE)

combined_data <- combined_data %>%
  mutate(density_category = ifelse(total_pop >= population_threshold, "High Density", "Low Density"))

# We calculate the case growth rate as total cases / total population
combined_data <- combined_data %>%
  mutate(case_growth_rate = total_cases / total_pop)

# The mobility data for high and low-density counties
mobility_summary <- combined_data %>%
  group_by(density_category) %>%
  summarise(
    avg_retail_and_recreation_change = mean(retail_and_recreation_percent_change_from_baseline, na.rm = TRUE),
    avg_grocery_and_pharmacy_change = mean(grocery_and_pharmacy_percent_change_from_baseline, na.rm = TRUE),
    avg_transit_stations_change = mean(transit_stations_percent_change_from_baseline, na.rm = TRUE),
    avg_case_growth_rate = mean(case_growth_rate, na.rm = TRUE)
  )

# Mobility summary data
print(mobility_summary)

library(tidyr)

# Reshaping it to long format for easier plotting of multiple mobility types
mobility_long <- combined_data %>%
  select(density_category,
         retail_and_recreation_percent_change_from_baseline,
         grocery_and_pharmacy_percent_change_from_baseline,
         transit_stations_percent_change_from_baseline) %>%
  pivot_longer(
    cols = c(retail_and_recreation_percent_change_from_baseline,
             grocery_and_pharmacy_percent_change_from_baseline,
             transit_stations_percent_change_from_baseline),
    names_to = "mobility_type",
    values_to = "percent_change"
  )

# Plotting the mobility pattern changes for each category
ggplot(mobility_long, aes(x = density_category, y = percent_change, fill = mobility_type)) +
  geom_bar(stat = "identity", position = "dodge") +
  labs(
    title = "Average Mobility Pattern Changes in High vs Low Population Density Counties",
    x = "Population Density Category",
    y = "Percentage Change from Baseline",
    fill = "Mobility Type"
  ) +
  theme_minimal()

library(ggplot2)

# Case Growth Rate (Total Cases / Total Population)
# Population Density Category: density_category (High Density or Low Density)

ggplot(combined_data, aes(x = density_category, y = total_cases / total_pop, color = density_category)) +
  geom_boxplot(outlier.shape = NA, alpha = 0.6) +  # Adding boxplot without outliers to avoid overlap
  geom_jitter(width = 0.2, alpha = 0.6) +          # Jitter to spread points for better visibility
  scale_y_log10() +                                # Applying logarithmic scale for better handling of outliers
  labs(
    title = "COVID-19 Case Growth Rates in High vs Low Population Density Counties",
    x = "Population Density Category",
    y = "Case Growth Rate (Total Cases / Total Population)"
  ) +
  theme_minimal() +
  theme(legend.position = "none")  # Removing the legend since density_category is already on the x-axis



## 3.4 How Do Socioeconomic Factors Affect the Ability of Counties to Mitigate COVID-19 Spread and Reduce Mortality Rates?

library(dplyr)
library(ggplot2)

# Assuming combined_data is already created

# Scatter plot for Median Income vs Total Cases with a logarithmic y-scale
ggplot(combined_data, aes(x = median_income, y = total_cases)) +
  geom_point(color = "blue", alpha = 0.6) +
  geom_smooth(method = "lm", color = "red", se = FALSE) +  # Linear regression line
  scale_y_log10() +  # Apply logarithmic scale to the y-axis
  labs(title = "Median Income vs Total COVID-19 Cases (Log Scale)",
       x = "Median Income",
       y = "Total COVID-19 Cases (Logarithmic Scale)") +
  theme_minimal()


# Highlight and label the counties with extreme total case values
highlighted_counties <- combined_data %>%
  filter(total_cases > quantile(total_cases, 0.99))  # Top 1% cases as an example

ggplot(combined_data, aes(x = median_income, y = total_cases)) +
  geom_point(color = "blue", alpha = 0.6) +
  geom_point(data = highlighted_counties, aes(x = median_income, y = total_cases), 
             color = "red", size = 3) +  # Highlight top counties
  geom_text(data = highlighted_counties, aes(label = county_name), 
            vjust = -0.5, color = "black", size = 3) +  # Label highlighted points
  scale_y_log10() +  # Logarithmic scale
  labs(title = "Highlighted Counties: Median Income vs Total COVID-19 Cases",
       x = "Median Income",
       y = "Total COVID-19 Cases (Logarithmic Scale)") +
  theme_minimal()

# 1. How Does Median Income Influence COVID-19 Transmission and Mortality Rates Across US Counties?
# Load required libraries
library(ggplot2)
library(dplyr)

# Ensure that combined_data exists and has the required columns
if (!exists("combined_data")) {
  stop("Error: combined_data not found. Please ensure it is properly loaded before running this script.")
}

# Ensure median_income and total_cases are numeric
combined_data <- combined_data %>%
  mutate(median_income = as.numeric(median_income),
         total_cases = as.numeric(total_cases),
         total_deaths = as.numeric(total_deaths))

# Scatter plot of Median Income vs. Total COVID-19 Cases
ggplot(combined_data, aes(x = median_income, y = total_cases)) +
  geom_point(color = "blue", alpha = 0.5) +
  geom_smooth(method = "lm", color = "red", se = TRUE) +
  labs(title = "Median Income vs. Total COVID-19 Cases",
       x = "Median Income (USD)",
       y = "Total COVID-19 Cases") +
  theme_minimal()

# Scatter plot of Median Income vs. Total COVID-19 Deaths
ggplot(combined_data, aes(x = median_income, y = total_deaths)) +
  geom_point(color = "purple", alpha = 0.5) +
  geom_smooth(method = "lm", color = "black", se = TRUE) +
  labs(title = "Median Income vs. Total COVID-19 Deaths",
       x = "Median Income (USD)",
       y = "Total COVID-19 Deaths") +
  theme_minimal()

# Log-transformed plot to manage skewness
ggplot(combined_data, aes(x = log(median_income), y = log(total_cases))) +
  geom_point(color = "darkgreen", alpha = 0.5) +
  geom_smooth(method = "lm", color = "orange", se = TRUE) +
  labs(title = "Log-Transformed Median Income vs. COVID-19 Cases",
       x = "Log of Median Income",
       y = "Log of Total COVID-19 Cases") +
  theme_minimal()



# Ensure necessary columns are numeric
combined_data <- combined_data %>%
  mutate(median_income = as.numeric(median_income),
         total_cases = as.numeric(total_cases),
         total_deaths = as.numeric(total_deaths))

# Create income brackets (Low, Middle, High)
combined_data <- combined_data %>%
  mutate(income_bracket = case_when(
    median_income < quantile(median_income, 0.33, na.rm = TRUE) ~ "Low Income",
    median_income < quantile(median_income, 0.66, na.rm = TRUE) ~ "Middle Income",
    TRUE ~ "High Income"
  ))

# Compute average death rate per bracket
income_death_rate <- combined_data %>%
  group_by(income_bracket) %>%
  summarise(avg_death_rate = mean(total_deaths / total_cases, na.rm = TRUE))

# Plot bar chart of death rate per income bracket
ggplot(income_death_rate, aes(x = income_bracket, y = avg_death_rate, fill = income_bracket)) +
  geom_bar(stat = "identity") +
  labs(title = "Average COVID-19 Death Rate by Income Bracket",
       x = "Income Bracket",
       y = "Death Rate (Total Deaths / Total Cases)") +
  theme_minimal()




# Ensure the necessary columns are numeric
combined_data <- combined_data %>%
  mutate(median_income = as.numeric(median_income),
         total_deaths = as.numeric(total_deaths))

# Remove missing or non-positive values to avoid computation issues
filtered_data <- combined_data %>%
  filter(!is.na(median_income) & !is.na(total_deaths) & median_income > 0 & total_deaths > 0)

# Density plot of total deaths by median income (log-transformed for better visualization)
ggplot(filtered_data, aes(x = log(median_income), y = log(total_deaths))) +
  geom_density_2d_filled(alpha = 0.5) +
  labs(title = "Density Distribution of COVID-19 Deaths by Income Level",
       x = "Log of Median Income",
       y = "Log of Total COVID-19 Deaths") +
  theme_minimal()


# 2.How Do Mobility Patterns Correlate with COVID-19 Case Growth in High vs. Low Median Income Counties?
# Ensure required columns are numeric
combined_data <- combined_data %>%
  mutate(median_income = as.numeric(median_income),
         total_cases = as.numeric(total_cases),
         total_pop = as.numeric(total_pop))

# Categorize counties based on median income
combined_data <- combined_data %>%
  mutate(income_category = ifelse(median_income > median(median_income, na.rm = TRUE), "High Income", "Low Income"))

# Compute mobility trends for each income category
mobility_summary <- combined_data %>%
  group_by(income_category) %>%
  summarise(avg_retail_and_recreation = mean(retail_and_recreation_percent_change_from_baseline, na.rm = TRUE),
            avg_grocery_and_pharmacy = mean(grocery_and_pharmacy_percent_change_from_baseline, na.rm = TRUE),
            avg_transit_stations = mean(transit_stations_percent_change_from_baseline, na.rm = TRUE))

# Convert to long format for easier plotting
mobility_long <- mobility_summary %>%
  pivot_longer(cols = starts_with("avg_"), names_to = "Mobility_Type", values_to = "Percent_Change")

# Bar plot comparing mobility trends by income category
ggplot(mobility_long, aes(x = Mobility_Type, y = Percent_Change, fill = income_category)) +
  geom_bar(stat = "identity", position = "dodge") +
  labs(title = "Average Mobility Change by Income Category",
       x = "Mobility Type",
       y = "Percent Change from Baseline") +
  theme_minimal()




# Compute case growth rate
combined_data <- combined_data %>%
  mutate(case_growth_rate = total_cases / total_pop)

# Box plot of case growth rate by income category
ggplot(combined_data, aes(x = income_category, y = case_growth_rate, fill = income_category)) +
  geom_boxplot(outlier.color = "red", outlier.size = 2) +
  geom_jitter(alpha = 0.3, width = 0.2, color = "black") +
  labs(title = "Case Growth Rate by Income Category",
       x = "Income Category",
       y = "Case Growth Rate (Total Cases / Total Population)") +
  theme_minimal()





# Ensure required columns are numeric
combined_data <- combined_data %>%
  mutate(transit_stations_percent_change_from_baseline = as.numeric(transit_stations_percent_change_from_baseline),
         case_growth_rate = total_cases / total_pop)

# Categorize mobility into Low, Medium, and High based on quantiles
combined_data <- combined_data %>%
  mutate(mobility_category = case_when(
    transit_stations_percent_change_from_baseline < quantile(transit_stations_percent_change_from_baseline, 0.33, na.rm = TRUE) ~ "Low Mobility",
    transit_stations_percent_change_from_baseline < quantile(transit_stations_percent_change_from_baseline, 0.66, na.rm = TRUE) ~ "Medium Mobility",
    TRUE ~ "High Mobility"
  ))

# Density plot of case growth rate for different mobility categories
ggplot(combined_data, aes(x = case_growth_rate, fill = mobility_category)) +
  geom_density(alpha = 0.5) +
  labs(title = "Density of Case Growth Rate Across Different Mobility Levels",
       x = "Case Growth Rate (Total Cases / Total Population)",
       y = "Density",
       fill = "Mobility Level") +
  theme_minimal()



# 3.How Do Socioeconomic Factors Influence COVID-19 Mortality Rates Across Counties?
# Ensure required columns are numeric
combined_data <- combined_data %>%
  mutate(median_income = as.numeric(median_income),
         total_deaths = as.numeric(total_deaths))

# Identify top 1% counties by total deaths
top_deaths_threshold <- quantile(combined_data$total_deaths, 0.99, na.rm = TRUE)

# Scatter plot with regression line and highlighting top 1% counties
ggplot(combined_data, aes(x = median_income, y = total_deaths)) +
  geom_point(alpha = 0.5, color = "blue") +
  geom_smooth(method = "lm", color = "red", se = TRUE) +
  geom_point(data = combined_data %>% filter(total_deaths >= top_deaths_threshold),
             aes(x = median_income, y = total_deaths), color = "red", size = 3) +
  labs(title = "Median Income vs. Total COVID-19 Deaths",
       x = "Median Income (USD)",
       y = "Total COVID-19 Deaths (Log Scale)") +
  scale_y_log10() +
  theme_minimal()






# Compute mortality rate
combined_data <- combined_data %>%
  mutate(mortality_rate = total_deaths / total_cases)

# Categorize counties based on median income
combined_data <- combined_data %>%
  mutate(income_category = ifelse(median_income > median(median_income, na.rm = TRUE), "High Income", "Low Income"))

# Box plot of mortality rate by income category
ggplot(combined_data, aes(x = income_category, y = mortality_rate, fill = income_category)) +
  geom_boxplot(outlier.color = "red", outlier.size = 2) +
  geom_jitter(alpha = 0.3, width = 0.2, color = "black") +
  labs(title = "COVID-19 Mortality Rate by Income Category",
       x = "Income Category",
       y = "Mortality Rate (Total Deaths / Total Cases)") +
  theme_minimal()




# Compute average mortality rate per income category
mortality_summary <- combined_data %>%
  group_by(income_category) %>%
  summarise(avg_mortality_rate = mean(mortality_rate, na.rm = TRUE))

# Bar plot comparing mortality rates by income category
ggplot(mortality_summary, aes(x = income_category, y = avg_mortality_rate, fill = income_category)) +
  geom_bar(stat = "identity") +
  labs(title = "Average COVID-19 Mortality Rate by Income Category",
       x = "Income Category",
       y = "Average Mortality Rate (Total Deaths / Total Cases)") +
  theme_minimal()



# GRADUATE PORTION :: 




# Load necessary libraries
library(tidyverse)
library(ggplot2)
library(ggrepel)
library(ggcorrplot)
library(DT)
library(dplyr)
library(skimr)
library(naniar)
install.packages("naniar")

# Load the new dataset
covid_data <- read.csv("C:\\Users\\default.LAPTOP-60DKOJUD\\Desktop\\Data Mining\\COVID-19\\COVID-19\\Covid Data.csv")

# Inspect the dataset
str(covid_data)
glimpse(covid_data)

# Summary of the dataset
skim_summary <- skim(covid_data)
print(skim_summary)

# Check for missing values
missing_values <- colSums(is.na(covid_data))
missing_table <- tibble(
  Feature = names(missing_values),
  MissingValues = missing_values
)
datatable(missing_table, caption = "Missing Values in Covid Data", options = list(pageLength = 10))

# Handle missing values (remove columns with more than 50% missing values)
covid_data_clean <- covid_data %>%
  select(where(~ mean(is.na(.)) <= 0.5))

# Remove duplicate rows
covid_data_clean <- covid_data_clean %>%
  distinct()

# Handle outliers (cap outliers using the 1st and 99th percentiles)
cap_outliers <- function(x, lower_p = 0.01, upper_p = 0.99) {
  if (is.numeric(x)) {
    quantiles <- quantile(x, probs = c(lower_p, upper_p), na.rm = TRUE)
    x <- ifelse(x < quantiles[1], quantiles[1],
                ifelse(x > quantiles[2], quantiles[2], x))
  }
  return(x)
}

covid_data_clean <- covid_data_clean %>%
  mutate(across(where(is.numeric), ~ cap_outliers(.x)))

# Summary statistics for numerical variables
numerical_vars <- covid_data_clean %>% select(where(is.numeric))
summary(numerical_vars)

# Frequency tables for categorical variables
categorical_vars <- covid_data_clean %>% select(where(is.character)) %>% names()
for (var in categorical_vars) {
  cat("\nFrequency Table for", var, ":\n")
  freq_table <- table(covid_data_clean[[var]], useNA = "ifany") %>% as.data.frame()
  freq_table <- freq_table %>% as_tibble() %>% 
    rename(Category = Var1, Frequency = Freq)
  print(freq_table)
  cat("\n")
}

# Correlation matrix for numerical variables
cor_matrix <- cor(covid_data_clean %>% select(where(is.numeric)), use = "complete.obs")
ggcorrplot(cor_matrix, type = "lower", lab = TRUE, title = "Correlation Matrix for Covid Data")

# Visualizations

# 1. Age Distribution of Patients
ggplot(covid_data_clean, aes(x = AGE)) +
  geom_histogram(binwidth = 5, fill = "blue", color = "black") +
  labs(title = "Age Distribution of COVID-19 Patients",
       x = "Age",
       y = "Count") +
  theme_minimal()

# 2. Gender Distribution
ggplot(covid_data_clean, aes(x = SEX, fill = SEX)) +
  geom_bar() +
  labs(title = "Gender Distribution of COVID-19 Patients",
       x = "Gender",
       y = "Count") +
  theme_minimal()

# 3. Patient Type (Hospitalized vs Non-Hospitalized)
ggplot(covid_data_clean, aes(x = PATIENT_TYPE, fill = PATIENT_TYPE)) +
  geom_bar() +
  labs(title = "Patient Type Distribution",
       x = "Patient Type",
       y = "Count") +
  theme_minimal()

# 4. Mortality Rate by Age Group
covid_data_clean %>%
  mutate(age_group = cut(AGE, breaks = seq(0, 100, by = 10))) %>%
  group_by(age_group) %>%
  summarise(mortality_rate = mean(DATE_DIED != "9999-99-99", na.rm = TRUE)) %>%
  ggplot(aes(x = age_group, y = mortality_rate)) +
  geom_bar(stat = "identity", fill = "red") +
  labs(title = "Mortality Rate by Age Group",
       x = "Age Group",
       y = "Mortality Rate") +
  theme_minimal()

# 5. Comorbidities and Mortality
comorbidities <- c("DIABETES", "COPD", "ASTHMA", "INMSUPR", "HIPERTENSION", "OTHER_DISEASE", "CARDIOVASCULAR", "OBESITY", "RENAL_CHRONIC", "TOBACCO")
comorbidity_data <- covid_data_clean %>%
  pivot_longer(cols = all_of(comorbidities), names_to = "Comorbidity", values_to = "Status") %>%
  filter(Status == 1) %>%
  group_by(Comorbidity) %>%
  summarise(mortality_rate = mean(DATE_DIED != "9999-99-99", na.rm = TRUE))

ggplot(comorbidity_data, aes(x = reorder(Comorbidity, -mortality_rate), y = mortality_rate)) +
  geom_bar(stat = "identity", fill = "purple") +
  labs(title = "Mortality Rate by Comorbidity",
       x = "Comorbidity",
       y = "Mortality Rate") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# 6. ICU Admission and Mortality
icu_mortality <- covid_data_clean %>%
  group_by(ICU) %>%
  summarise(mortality_rate = mean(DATE_DIED != "9999-99-99", na.rm = TRUE))

ggplot(icu_mortality, aes(x = ICU, y = mortality_rate, fill = ICU)) +
  geom_bar(stat = "identity") +
  labs(title = "Mortality Rate by ICU Admission",
       x = "ICU Admission",
       y = "Mortality Rate") +
  theme_minimal()

# 7. Pneumonia and Mortality
pneumonia_mortality <- covid_data_clean %>%
  group_by(PNEUMONIA) %>%
  summarise(mortality_rate = mean(DATE_DIED != "9999-99-99", na.rm = TRUE))

ggplot(pneumonia_mortality, aes(x = PNEUMONIA, y = mortality_rate, fill = PNEUMONIA)) +
  geom_bar(stat = "identity") +
  labs(title = "Mortality Rate by Pneumonia Status",
       x = "Pneumonia",
       y = "Mortality Rate") +
  theme_minimal()

# 8. Intubation and Mortality
intubed_mortality <- covid_data_clean %>%
  group_by(INTUBED) %>%
  summarise(mortality_rate = mean(DATE_DIED != "9999-99-99", na.rm = TRUE))

ggplot(intubed_mortality, aes(x = INTUBED, y = mortality_rate, fill = INTUBED)) +
  geom_bar(stat = "identity") +
  labs(title = "Mortality Rate by Intubation Status",
       x = "Intubation",
       y = "Mortality Rate") +
  theme_minimal()

# 9. Classification Final (Severity) and Mortality
classification_mortality <- covid_data_clean %>%
  group_by(CLASIFFICATION_FINAL) %>%
  summarise(mortality_rate = mean(DATE_DIED != "9999-99-99", na.rm = TRUE))

ggplot(classification_mortality, aes(x = CLASIFFICATION_FINAL, y = mortality_rate, fill = CLASIFFICATION_FINAL)) +
  geom_bar(stat = "identity") +
  labs(title = "Mortality Rate by COVID-19 Severity Classification",
       x = "Classification Final",
       y = "Mortality Rate") +
  theme_minimal()

# 10. Pregnancy and Mortality (for Female Patients)
pregnancy_mortality <- covid_data_clean %>%
  filter(SEX == 2) %>%  # Assuming 2 represents female
  group_by(PREGNANT) %>%
  summarise(mortality_rate = mean(DATE_DIED != "9999-99-99", na.rm = TRUE))

ggplot(pregnancy_mortality, aes(x = PREGNANT, y = mortality_rate, fill = PREGNANT)) +
  geom_bar(stat = "identity") +
  labs(title = "Mortality Rate by Pregnancy Status (Female Patients)",
       x = "Pregnancy",
       y = "Mortality Rate") +
  theme_minimal()
