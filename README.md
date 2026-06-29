# Facebook Engagement Analysis in R

## Overview

This repository contains an R-based analysis of Facebook engagement across Australian banking brands.

The analysis examines how two variables, textual sincerity and content type, are associated with engagement measured by likes, comments, and shares.

The project demonstrates a structured data analysis workflow, including data preprocessing, feature engineering, exploratory analysis, visualisation, and linear regression.

---

## Objectives

- Analyse Facebook engagement using likes, comments, and shares.
- Measure textual sincerity using a dictionary-based approach.
- Compare engagement across different content types.
- Explore relationships between the selected variables using linear regression.

---

## Dataset

The dataset contains Facebook posts from several Australian banking brands and includes:

- Post text
- Content type
- Creation time
- Reaction counts
- Likes
- Comments
- Shares

**Note:** The dataset is not included in this repository.

---

## Analysis Workflow

### 1. Data Preparation

- Imported the dataset into R
- Converted variables to appropriate data types
- Handled missing values
- Created engagement variables
- Extracted date and time features
- Created dummy variables for content type

### 2. Text Analysis

- Converted post text to lowercase
- Removed punctuation, numbers, URLs, and stopwords
- Applied a dictionary-based approach using the **quanteda** package
- Calculated a sincerity score for each post

### 3. Exploratory Analysis

- Generated descriptive statistics
- Examined correlations
- Visualised engagement distributions
- Compared engagement across content types

### 4. Regression Analysis

Built linear regression models using:

- Likes
- Comments
- Shares

as dependent variables.

Regression diagnostics included:

- Residual plots
- Normality checks
- Homoscedasticity checks
- Variance Inflation Factor (VIF)
- Durbin–Watson Test
- Cook's Distance

---

## Tools

- R
- tidyverse
- dplyr
- ggplot2
- quanteda
- lubridate
- psych
- nortest
- effects
- car

---

## Repository Contents

| File | Description |
|------|-------------|
| `facebook_engagement_analysis.R` | Complete R script containing the analysis workflow. |

---

## Skills Demonstrated

- Data preprocessing
- Feature engineering
- Dictionary-based text analysis
- Exploratory data analysis
- Data visualisation
- Correlation analysis
- Linear regression
- Regression diagnostics

---

## Notes

This repository is intended to demonstrate the implementation of a data analysis workflow in R using social media data.

---

## Acknowledgements

The Brand Personality dictionary used in this analysis was provided as part of the course materials (MKTG5504 Big Data in Marketing, The University of Western Australia) and is included here solely to demonstrate the analysis workflow.
