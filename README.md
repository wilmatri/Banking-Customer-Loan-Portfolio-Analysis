# Banking Customer & Loan Portfolio Analysis

**Data Analytics Portfolio Project | R & RStudio**

## Project Overview

This project analyzes simulated banking data to explore customer profiles, account characteristics, credit scores, and loan portfolio performance.

The analysis aims to identify patterns in customer financial profiles, examine loan distribution and characteristics, and generate insights through data cleaning, exploratory data analysis (EDA), statistical summaries, and data visualization.

**Dataset Disclaimer:** All datasets used in this project are simulated sample data and do not represent actual bank records or real customer information.

## Dataset Overview

| Dataset | Records |
|---|---:|
| Customers | 50,000 |
| Accounts | 75,000 |
| Cards | 100,000 |
| Loans | 30,000 |
| Branches | 500 |
| Merchants | 5,000 |

## Tools & Technologies

- **Programming Language:** R
- **Development Environment:** RStudio
- **Data Manipulation:** tidyverse, janitor
- **Data Visualization:** ggplot2
- **Date Processing:** lubridate

## Analysis Scope

### 1. Data Preparation
- Data inspection and structure assessment
- Data quality checks
- Data cleaning and preparation

### 2. Customer Analysis
- Customer demographic and financial profiling
- Credit score segmentation
- Customer account distribution
- Account balance analysis

### 3. Loan Portfolio Analysis
- Loan distribution and portfolio value
- Loan amount analysis
- Loan interest rate analysis
- Customer-level loan profiling

### 4. Data Visualization
- Statistical summaries
- Exploratory data visualizations
- Analytical reporting

## Key Findings

- Analyzed **50,000 customer records**.
- Identified **75,000 accounts** and **100,000 cards**.
- Analyzed **30,000 loan records** from **22,586 customers**.
- Total loan portfolio value reached approximately **USD 4.50 billion**.
- Average loan amount was approximately **USD 150,089**.
- Average loan interest rate was approximately **8.51%**.
- Customers in the Poor credit category represented approximately **50.8%** of the customer dataset.

## Project Outputs

The project generates:

- Cleaned and preprocessed banking datasets
- Data quality assessment results
- Statistical summary tables
- Six PNG data visualizations
- HTML analytical report

## Data Visualizations

The following visualizations present key findings from the customer, account, and loan portfolio analyses.

### Customer & Credit Profile

![Credit Score Distribution](report/figures/credit_score_distribution.png)

### Account Analysis

![Accounts per Customer](report/figures/accounts_per_customer.png)

![Average Balance by Account Type](report/figures/average_balance_by_account_type.png)

### Loan Portfolio Analysis

![Loans per Customer](report/figures/loans_per_customer.png)

![Loan Amount by Credit Score](report/figures/loan_amount_by_credit_score.png)

![Interest Rate Distribution](report/figures/interest_rate_distribution.png)

## Repository Structure

```text
Banking-Customer-Loan-Portfolio-Analysis/
├── data/
├── scripts/
│   └── 01_data_understanding.R
├── output/
├── report/
│   ├── figures/
│   │   ├── accounts_per_customer.png
│   │   ├── average_balance_by_account_type.png
│   │   ├── credit_score_distribution.png
│   │   ├── interest_rate_distribution.png
│   │   ├── loan_amount_by_credit_score.png
│   │   └── loans_per_customer.png
│   └── portfolio_report.html
└── README.md
```

## Project Report

Explore the full analysis and visualizations in the [Banking Customer & Loan Portfolio Analysis Report](report/portfolio_report.html).

## Disclaimer

This project uses simulated banking data for educational, data exploration, and portfolio development purposes. The findings do not represent actual banking institutions, customers, or financial transactions.

## Author

**Wilma Tri Andayani**

Data Analytics Portfolio Project
