[README-Market-Intelligence.md](https://github.com/user-attachments/files/30099364/README-Market-Intelligence.md)
# Real Estate Market Intelligence — Ranking 25 U.S. Metros by Risk &amp; Return

> **Best Research Project Award** · Visual Analytics (MAR657) · Pace University, Lubin School of Business, 2026

An end-to-end market-intelligence study that engineers a multi-market dataset and ranks U.S. multifamily metros by **risk-adjusted return**, combining clustering, regression, and geospatial visualization in R and Tableau.

---

## Business question
Which U.S. multifamily markets offer the strongest risk-adjusted returns — and how do metros group together by their underlying risk/return profiles?

## Data
- **2,908 records** across **25 U.S. metropolitan markets**
- **47 variables** spanning market, pricing, and performance dimensions
- Cleaned and validated before modeling (see EDA report)

## Approach
1. **Exploratory data analysis** — profiling, cleaning, and validation (`MAR657_EDA_Analysis.R`; rendered as `MAR657_EDA_Report.html`)
2. **K-means clustering** — grouping metros into distinct risk/return segments
3. **Regression modeling** — identifying the drivers of market return (`MAR657_Full_Model.R`)
4. **Geospatial visualization** — choropleth and interactive maps (`MAR657_Maps_Interactive_Graphs.R`), extended into published Tableau dashboards

## Key results
- A **ranked risk–return framework** across all 25 metros
- Market **clusters** that separate high-return / higher-volatility metros from stable, lower-yield ones
- Interactive dashboards published on Tableau Public for exploration by market

## Explore the dashboards
**Live Tableau visuals →** https://public.tableau.com/app/profile/eisenhower.agyekum.yamoah

## Repository contents
| File | What it is |
|------|------------|
| `MAR657_EDA_Analysis.R` | Data cleaning and exploratory analysis |
| `MAR657_EDA_Report.html` | Rendered EDA report (open in a browser) |
| `MAR657_Full_Model.R` | K-means clustering and regression models |
| `MAR657_Maps_Interactive_Graphs.R` | Choropleth and interactive mapping |

## Tools
**R** · **Tableau**

## Author
**Eisenhower Agyekum-Yamoah** — MBA, Business Analytics &amp; Finance (Pace University, Lubin School of Business)
[LinkedIn](https://www.linkedin.com/in/eisenhower-agyekum-yamoah) · [Tableau Public](https://public.tableau.com/app/profile/eisenhower.agyekum.yamoah)
