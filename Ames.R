
#library installation
library(tidyverse)
library(dplyr)
library(ggplot2)
library(scales)
library(patchwork)
library(olsrr)
library(dplyr)

options(scipen = 999)

#Data viewing
data = read_csv("AmesHousing.csv")
nrow(data)
colnames(data)
summary(data)

quantitative = sum(sapply(data, is.numeric))
quantitative

qualitative = sum(!sapply(data, is.numeric))
qualitative

#Data Cleaning
#I have downloaded the data set.
#I then loaded the tidyverse Library to allow me explore the data
#I read through the csv file, and i have a total of 2930 rows 
#and 82 rows(37 quantitative and 42 qualitative)


missing_summary = data.frame(
  missing_count = colSums(is.na(data)),
  missing_pct   = round(colSums(is.na(data)) / nrow(data) * 100, 2)
)
missing_summary

#I then check for missing values and calculate the percentage from the total missing values
#I break it down into three groups (high(80.5%-96.3%), medium(1%-6%), low(<1%))

#For the columns with high number of missing values, I took them out as they didn't have enough information to give informed analysis.
clean_data = data %>%
  select(-Alley, -`Pool QC`, -Fence, -`Misc Feature`)

#For the columns with medium number of missing values, 
#For qualitative columns, i inputted "None" in place of the missing values, and For qunatitative columns, i replaces missing values with 0
clean_data = clean_data %>%
    mutate(
    `Bsmt Qual` = replace_na(`Bsmt Qual`, "None"),
    `Bsmt Cond` = replace_na(`Bsmt Cond`, "None"),
    `Bsmt Exposure` = replace_na(`Bsmt Exposure`, "None"),
    `BsmtFin Type 1` = replace_na(`BsmtFin Type 1`, "None"),
    `BsmtFin Type 2` = replace_na(`BsmtFin Type 2`, "None"),
    `Fireplace Qu` = replace_na(`Fireplace Qu`, "None"),
    `Garage Type` = replace_na(`Garage Type`, "None"),
    `Garage Finish` = replace_na(`Garage Finish`, "None"),
    `Garage Qual` = replace_na(`Garage Qual`, "None"),
    `Garage Cond` = replace_na(`Garage Cond`, "None")
  ) %>%
  mutate(
    `Garage Yr Blt` = replace_na(`Garage Yr Blt`, 0)
  )


#For the columns with a small number of missing values, 
#For qualitative columns, i inputted the median value to preserve robustness to skewness in place of the missing values, 
#and For quantitative columns, i replaces missing values with the modal values of each column
low_missing_numeric = c(
  "Mas Vnr Area",
  "BsmtFin SF 1",
  "BsmtFin SF 2",
  "Bsmt Unf SF",
  "Total Bsmt SF",
  "Garage Cars",
  "Garage Area",
  "Bsmt Full Bath",
  "Bsmt Half Bath",
  "Lot Frontage")
for (col in low_missing_numeric) {
  med = median(clean_data[[col]], na.rm = TRUE)
  clean_data[[col]][is.na(clean_data[[col]])] = med
}


low_missing_categorical = c(
  "Mas Vnr Type",
  "Electrical")
for (col in low_missing_categorical) {
  med = median(clean_data[[col]], na.rm = TRUE)
  clean_data[[col]][is.na(clean_data[[col]])] = med
}


#checking to see that data has been filled
clean_data

missing_summary = data.frame(
  missing_count = colSums(is.na(clean_data)),
  missing_pct   = round(colSums(is.na(clean_data)) / nrow(clean_data) * 100, 2)
)
missing_summary

#In this analysis, I would be answering a couple of questions
# 1. What features most strongly drive house prices? Are prices primarily driven by size, quality, age, or functionality?

# I then write a code to calculate the correlation of each numeric variable to 
# the Sales Price. This would allow us understand which variable strongly affect
# the sales price.
# After the code is run, I am going to take a closer look at the Variables with
# correlation coefficient >0.6, therefore we have the following:
#       VARIABLE                      CORRELATION WITH SP
# 1     Overall Qual                    0.799
# 2      Gr Liv Area                    0.707
# 3      Garage Cars                    0.648
# 4      Garage Area                    0.640
# 5    Total Bsmt SF                    0.632
# 6       1st Flr SF                    0.622

numeric_col = clean_data %>%
  select_if(is.numeric)
  
  
sales_cor = cor(numeric_col$SalePrice, numeric_col, use = "pairwise.complete.obs")

sales_cor_vec = as.vector(sales_cor)

sales_cor_table = data.frame(
  Variable = colnames(sales_cor),
  CorrelationWithSalePrice = as.numeric(sales_cor))
  sales_cor_table$CorrelationWithSalePrice = round(sales_cor_table$CorrelationWithSalePrice, 3)
  sales_cor_table = sales_cor_table[order(-sales_cor_table$CorrelationWithSalePrice), ]

sales_cor_table = sales_cor_table %>%
  filter(Variable != "SalePrice")

sales_cor_table$Variable = factor(
  sales_cor_table$Variable,
  levels = sales_cor_table$Variable)

ggplot(sales_cor_table,
       aes(x = Variable,y = "SalePrice",
           fill = CorrelationWithSalePrice)) +
  geom_tile(color = "grey") +
  scale_fill_gradient2(
    low = "blue",
    mid = "white",
    high = "orange",
    midpoint = 0,
    limits = c(-0.2, 0.8),
    breaks = seq(-0.2, 0.8, by = 0.1)
  ) +
  labs(
    title = "Correlation with SalePrice",
    x = "Variable",
    y = "",
    fill = "Correlation"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    axis.text.y = element_blank(),
    axis.ticks.y = element_blank()
  )

# I then do a deeper dive into the individual variables to see their
# relationship witht he Sales Price.

# Overall Quality - boxplot
ggplot(numeric_col, 
       aes(x = factor(`Overall Qual`), y = SalePrice)) +
  geom_boxplot(fill = "skyblue", color = "darkblue") +
  labs(
    title = "SalePrice by Overall Quality",
    x = "Overall Quality",
    y = "SalePrice ($)"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1)
  )

#Ground Living Area - Scatterplot
ggplot(numeric_col, aes(x = `Gr Liv Area`, y = SalePrice)) +
  geom_point(color = "blue", size = 2) +   
  labs(
    title = "SalePrice vs Ground Living Area",
    x = "Gr Liv Area",
    y = "SalePrice"
  ) +
  theme_minimal()


#Garage Cars - Boxplot
ggplot(numeric_col, 
       aes(x = factor(`Garage Cars`), y = SalePrice)) +
  geom_boxplot(fill = "skyblue", color = "darkblue") +
  labs(
    title = "SalePrice by Garage Cars",
    x = "Garage Cars",
    y = "SalePrice ($)"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1)
  )

#Garage Area - Scatterplot
ggplot(numeric_col, aes(x = `Garage Area`, y = SalePrice)) +
  geom_point(color = "blue", size = 2) +   
  labs(
    title = "SalePrice vs Garage Area",
    x = "Garage Area",
    y = "SalePrice"
  ) +
  theme_minimal() 


#Total Basement - Scatterplot
ggplot(numeric_col, aes(x = `Total Bsmt SF`, y = SalePrice)) +
  geom_point(color = "blue", size = 2) +   
  labs(
    title = "SalePrice vs Total Basement",
    x = "Total Basement",
    y = "SalePrice"
  ) +
  theme_minimal()


#Garage Area - Scatterplot
ggplot(numeric_col, aes(x = `1st Flr SF`, y = SalePrice)) +
  geom_point(color = "blue", size = 2) +   
  labs(
    title = "SalePrice vs First Floor Square feet",
    x = "Garage Area",
    y = "SalePrice"
  ) +
  theme_minimal()
    

#2. How much does location (Neighborhood) segment the housing market?
# Plotting a box plot to see the sale prices varying across different neighbourhoods. 
# I only included neighbourhoods that had more than 100 houses

neighbourhoods = clean_data %>%
  count(Neighborhood, sort = TRUE)
as.data.frame(neighbourhoods)

top_neighbourhoods = clean_data %>%
  count(Neighborhood, sort = TRUE) %>%
  filter(n>100)


clean_data_top_neighbourhood = clean_data %>%
  filter(Neighborhood %in% top_neighbourhoods$Neighborhood)


ggplot(clean_data_top_neighbourhood, 
       aes(x = reorder(Neighborhood, -SalePrice, FUN = median),y = SalePrice)) +
  geom_boxplot(fill = "skyblue", color = "darkblue") +
  scale_y_continuous(labels = scales::comma) +
  labs(
    title = "SalePrice by Top Neighborhoods",
    x = "Neighborhood",
    y = "Sale Price ($)"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1) )



# Calculate mean Sale Price by Neighborhood to properly rank according to low, med or high.
neighborhood_stats = clean_data_top_neighbourhood %>%
  group_by(Neighborhood) %>%
  summarise(
    MeanPrice = mean(SalePrice, na.rm = TRUE),
    MedianPrice = median(SalePrice, na.rm = TRUE),
    Count = n()
  ) %>%
  arrange(desc(MeanPrice))  
as.data.frame(neighborhood_stats)

# To examine whether location alone segments the housing market, I analyzed sale 
# price distributions across neighborhoods with more than 100 observations. 
# Boxplots reveal clear differences in median prices and variability across 
# neighborhoods. This was reinforced by ranking neighborhoods based on mean and 
# median sale prices, which showed consistent high-, mid-, and low-price tiers. 
# These results indicate that neighborhood plays a substantial role in determining 
# house prices, independent of individual property characteristics.



#3. How do age and renovation affect house prices?
# I have created two scatter plots to allow me understand the trends among the ages
# of the house, as well as the the years since remodelling.


clean_data = clean_data %>%
  mutate(
    HouseAge = pmax(0,`Yr Sold` - `Year Built`),
    YearsSinceRemodel = pmax(0, `Yr Sold` - `Year Remod/Add`) )


clean_data %>%
  select(HouseAge, YearsSinceRemodel) %>%
  head()

summary(clean_data$HouseAge)
summary(clean_data$YearsSinceRemodel)


# Scatter plot: HouseAge vs SalePrice
HouseAge_plot =
  ggplot(clean_data, aes(x = HouseAge, y = SalePrice)) +
  geom_point(alpha = 0.5, color = "blue") +
  geom_smooth(method = "lm", color = "red", se = TRUE) + 
  labs(
    title = "SalePrice vs House Age",
    x = "House Age (Years)",
    y = "Sale Price ($)"
  ) +
  theme_minimal()


# Scatter plot: YearsSinceRemodel vs SalePrice
RemodelYears_plot = 
  ggplot(clean_data, aes(x = YearsSinceRemodel, y = SalePrice)) +
  geom_point(alpha = 0.5, color = "green") +
  geom_smooth(method = "lm", color = "red", se = TRUE) +
  labs(
    title = "SalePrice vs Years Since Remodel",
    x = "Years Since Remodel",
    y = "Sale Price ($)"
  ) +
  theme_minimal()

HouseAge_plot + RemodelYears_plot

# Sale Price vs. House Age (Paragraph 1)
# The left graph shows the relationship between a house’s age and its sale price. Each point represents a home, and the red line indicates the overall trend. As house age increases, the sale price generally decreases, which suggests that newer homes tend to sell for higher prices than older ones.
# Sale Price vs. House Age (Paragraph 2)
# The wide spread of points, especially among newer houses, shows that age alone does not determine price. Some new homes sell for very high prices while others do not, meaning factors such as size, location, and quality also play major roles. However, very old houses are less likely to sell at high prices, reinforcing the negative impact of age on value.
# Sale Price vs. Years Since Remodel (Paragraph 3)
# The right graph shows how sale price relates to the number of years since a house was last remodeled. The downward-sloping red line indicates that homes remodeled more recently tend to sell for higher prices, while those remodeled longer ago usually sell for less.
# Sale Price vs. Years Since Remodel (Paragraph 4)
# Compared to house age, the decline in price is more gradual, suggesting remodeling helps maintain a home’s value over time. Even older homes can achieve higher sale prices if they have been remodeled recently, showing that updates can partially offset the effects of aging.


