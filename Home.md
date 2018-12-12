---
title: "Google Play Store - Analytics on Android app usage."
output: html_notebook
---
Course : CS544 - Foundation of Analytics  
Facilitator: Teresa Filshtein


```{r, echo=FALSE}
# Include the libraries needed for this analysis.
library(plotly)
library(stringr)
library(tidyverse)
library(lubridate)
```


## Overview 
***

Google Play Store is gigantic marketplace for Android mobile applications. Companies and individuals can host apps to 
reach potential customers. 

## Data prep
***
As part of the data prepration phase, follow below steps before starting with our analysis:  
  1. Lets first download the the data set from Kaggle.  
        + link: https://www.kaggle.com/lava18/google-play-store-apps/home  
  2. Click on the 'Download' button to get a zip file containing the dataset.  
  3. Extract the dataset from zip file and place it into /home/<user>/cs544Project/  
      + googleplaystore_user_reviews.csv
      + googleplaystore.csv
  4. Start with data preperation.
a.  Summary of data
```{r}
appDataFile <- "/Users/vamshidhar/Google\ Drive/MSCIS/subjects/METCS544_Analytics/final_project/googleplaystore.csv"
appUserReviewsFile <- "/Users/vamshidhar/Google\ Drive/MSCIS/subjects/METCS544_Analytics/final_project/googleplaystore_user_reviews.csv"
playstore_data <- read.csv(file = appDataFile, header = TRUE)  
playstore_reviews <- read.csv(file = appUserReviewsFile, header = TRUE) 

# Display the internal structure of an R object. Somewhat similar to 'summary'
str(playstore_data)
str(playstore_reviews)

# summary(playstore_data) # does not show the data types. Data displayed in columunar style.
```


b. Data cleanup.
Data has mixed type of values, i.e. strings and numerics. Move to a common data type.  
For e.g. Content.Rating: Factor w/ 7 levels "","Adults only 18+",..: 3 3 3 6 3 3 3 3 3 3 ...
```{r}
playstore_data.clean <- playstore_data %>%
mutate(
    # Eliminate some characters to transform Installs to numeric
    Installs = gsub("\\+", "", as.character(Installs)),
    Installs = as.numeric(gsub(",", "", Installs)),
    # Eliminate M to transform Size to numeric
    Size = gsub("M", "", Size),
    # Replace cells with k to 0 since it is < 1MB
    Size = ifelse(grepl("k", Size), 0, as.numeric(Size)),
    # Transform reviews to numeric
    Reviews = as.numeric(Reviews),
    # Remove currency symbol from Price, change it to numeric
    Price = as.numeric(gsub("\\$", "", as.character(Price))),
    # Last Updated to date format
    Last.Updated = mdy(Last.Updated),
    # Replace "Varies with device" to NA since it is unknown
    Min.Android.Ver = gsub("Varies with device", NA, Android.Ver),
    # Keep only version number to 1 decimal
    Min.Android.Ver = as.numeric(substr(Min.Android.Ver, start = 1, stop = 3)),
    # Drop old Android version column
    Android.Ver = NULL
  ) %>%
  filter(
    # Two apps had type as 0 or NA, they will be removed 
    Type %in% c("Free", "Paid")
  )


str(playstore_data.clean)
```


c. Duplicate records
```{r}
nrow(playstore_data) - nrow(playstore_data %>% distinct())
```

d. NA values


 [1] "App"            "Category"       "Rating"         "Reviews"        "Size"           "Installs"      
 [7] "Type"           "Price"          "Content.Rating" "Genres"         "Last.Updated"   "Current.Ver"   
[13] "Android.Ver"  

## Analyze the data
***
• Do the analysis as in Module3 for at least one categorical variable and at least one numerical variable. Show appropriate plots for your data.
1a. Analysis on Categorical variable (factors) [as in Module3] - Category, Genres
Definition : Variables that can take different values. Similar to ENUMs.
```{r}
fivenum(playstore_data.clean$Rating)
```




• Do the analysis as in Module3 for at least one set of two or more variables. Show appropriate plots for your data.
• Pick one variable with numerical data and examine the distribution of the data.
• Draw various random samples of the data and show the applicability of the Central Limit Theorem for this variable.
• Show how various sampling methods can be used on your data. What are your conclusions if these samples are used instead of the whole dataset.


Number of Installs by Category
```{r}
ax <- list (
  showgrid = TRUE,
  showline = TRUE,
  categoryorder="trace"
)

ay <- list (
  showgrid = TRUE,
  showline = TRUE
)

installs_by_category <- playstore_data.clean %>%
  count(Category, Installs) %>%
  group_by(Category) %>%
  summarize(
    TotalInstalls = sum(as.numeric(Installs))
  ) %>%
  arrange(-TotalInstalls)
plot_ly(x=installs_by_category$Category, y=installs_by_category$TotalInstalls, type = 'bar') %>% 
  layout(xaxis = ax, yaxis = ay)

```



1b. Analysis on numerical variable [as in Module3] - Rating, Reviews 


2a. Analysis on more than two variable [as in Module3]


3. Distribution of a numerical variable. 

4. Random samples and central limit theorem

5. Sampling methods with conclusions if these samples are used instead of whole dataset



