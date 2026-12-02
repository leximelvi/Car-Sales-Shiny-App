# Who's Buying the Car? An Interactive Car Sales Dashboard in R Shiny

**[Open the live app](https://leximelvi.shinyapps.io/Car_Sales/)** · **[Presentation slides](https://www.icloud.com/keynote/08cQDVIM6EVZU_-G8GL_eLQ-g#R_Project)**

<img width="1487" height="655" alt="Screenshot 2026-12-02 at 10 57 41 AM" src="https://github.com/user-attachments/assets/a7bcfdce-346f-4780-9d6d-a0e8dbba4fb5" />

## The problem

Car dealers and marketers need to know who their buyers are and what they buy, so they can stock the right cars and target the right customers. I built an interactive app that lets a sales or marketing team explore **23,906 car sales** across 30 brands and 7 dealer regions, and answer questions like:

- Which brands, models, and body styles bring in the most revenue?
- Do higher-income buyers choose more expensive cars?
- How do color and transmission choices differ by buyer gender and region?

## Key findings

- **Income barely predicts what people spend on a car.** Across individual buyers, the correlation between annual income and car price was essentially zero (r = 0.01). Even comparing brand averages, it was weak (r = 0.22). For marketers, that means income alone is a poor way to target buyers.
- **A few brands drive the most revenue.** Chevrolet, Ford, and Dodge each brought in about $44–48 million, roughly eight to nine times the lowest-earning brands.
- **Austin was the top dealer region**, with the most sales (4,135) and the most revenue ($117 million).
- **Buyers were 79% male**, yet the average price paid by men and women was nearly identical (about $28,000).
- **Pale white was the most popular color** (47% of sales), and automatic and manual transmissions were close to evenly split (53% vs. 47%).
- **Data quality flag:** 22% of buyers list an annual income of exactly $13,500, which looks like a placeholder value rather than real incomes. Any income analysis should treat these with caution.

## What the app does

| Tab | What you can explore |
|---|---|
| **Car Sales Report** | Overview of the project and the dataset |
| **Car Company Features** | Price distribution, body styles, colors, and buyer gender for any brand |
| **Car Price vs Income** | Average price vs. buyer income by brand, then drill down by model, body style, and dealer region |
| **Buyer Preferences** | Sankey diagram tracing gender and region through to transmission and color choices |
| **Totals** | Revenue and number of sales by region, income range, brand, color, transmission, gender, or body style |

## Data

[Car Sales Report dataset on Kaggle](https://www.kaggle.com/datasets/missionjee/car-sales-report): 23,906 sales and 16 columns. I narrowed it to the 9 columns relevant to the question: company, model, body style, color, transmission, price, buyer gender, buyer annual income, and dealer region.

## Approach

1. **Cleaning and preparation:** selected the relevant columns and grouped buyer incomes into ranges for comparison.
2. **Analysis:** summarized sales and revenue by brand, model, and region, and measured the relationship between buyer income and car price.
3. **App design:** built an interactive Shiny app where filters update linked charts, so non-technical users can answer their own questions.

## How to run it

1. Install [R](https://cran.r-project.org/) and [RStudio](https://posit.co/download/rstudio-desktop/).
2. Install the packages in the R console:
   ```r
   install.packages(c("shiny", "bslib", "plotly", "dplyr", "ggplot2", "tidyr", "forcats"))
   ```
3. Clone this repo and open `Shiny App.Rproj` in RStudio.
4. Open `Car_Sales/ui.R` and click **Run App**.

## Repo structure

```
├── Car_Sales/
│   ├── ui.R             # app layout
│   ├── server.R         # charts and calculations
│   ├── car_sales.csv    # data used by the app
│   └── www/             # images
├── car_sales.csv        # copy for running code from the project folder
└── Shiny App.Rproj
```

## Tools

R · Shiny · bslib · plotly · ggplot2 · dplyr · tidyr

---
**Alexandra Melville** · [LinkedIn](https://www.linkedin.com/in/alexandra-melville)
