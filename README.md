# Toronto Major Crime Indicators (MCI) — 2014–2024

As a newcomer to Toronto, I wanted to learn more about the city beyond opinions to compare what people say about it with what **real data** shows.  
Using the **City of Toronto’s Major Crime Indicators (MCI)** dataset, I conducted an exploratory data analysis (EDA) in R to uncover how crime patterns have evolved across neighbourhoods and over time.

---

## 🔍 Project Overview
This project focuses on performing a **real exploratory data analysis (EDA)** using **R**, including:
- Data cleaning and preprocessing with `tidyverse` and `janitor`
- Trend analysis of crime events from **2014 to 2024**
- Seasonal and temporal visualizations
- Neighbourhood-level aggregation

---

## 📊 Files in this Repository

| File | Description |
|------|--------------|
| `mci_analysis.R` | Complete R script used for data loading, cleaning, and visualization |
| `Toronto Major Crime Indicators (MCI) - 2014-2024.pdf` | Final presentation summarizing the key findings |
| `README.md` | Overview of the project (this file) |

---

## 📈 Dataset

The dataset is publicly available via the City of Toronto’s Open Data Portal:  
👉 [Major Crime Indicators (MCI) – City of Toronto](https://open.toronto.ca/dataset/major-crime-indicators/)

It includes all major crime occurrences reported to the **Toronto Police Service** since 2014, including:
- Date and time of occurrence  
- Location (neighbourhood, police division, and coordinates)  
- Type of offense and crime category  

---

## 🧠 Key Insights
- Total reported crime levels have increased **42%** over the past decade, with an average growth of **4-5% annually**.  
- **Summer months** consistently show higher incident volumes than winter months.  
- The **Waterfront Communities–The Island** and **Church–Yonge Corridor** areas report the highest total number of incidents.  
- **Assault** and **Break & Enter** dominate across most central neighbourhoods, while **Auto Theft** is concentrated in outer regions like West Humber–Clairville.

---

## 🧰 Tools and Libraries

**Language:** R  
**Main Packages:**  
`tidyverse`, `ggplot2`, `dplyr`, `janitor`, `lubridate`, `ggrepel`  

---

## 📰 Related Medium Article

This repository accompanies my Medium story:  
👉 [Exploring Toronto’s Crime Data (2014–2024): A Real EDA in R](https://medium.com/@ikenigs/exploring-torontos-crime-data-2014-2024-a-real-eda-in-r-91dc028bb02a)

The article summarizes the analysis in a narrative format and focuses on data storytelling and visual insights.

---

## 🚀 Next Steps
This was an **initial exploration** — upcoming iterations will include:
- Deep-dive by **crime type** (e.g., Assault, Robbery, Auto Theft)  
- **Hourly and weekday analysis** per category  
- **Geospatial mapping** of crime intensity across Toronto

---

