Jeeny Ride-Hailing Demand-Supply Analysis
Optimizing Driver Allocation to Improve Fulfillment Rates
Author: Hasanhejleh
---

📌 Overview
This repository contains the code and analysis for Jeeny's operational strategy to address undersupply in peak hours (2AM–8AM and 6PM–11PM). The goal is to increase fulfillment rates to 65%+ by quantifying driver-hour gaps and modeling future scenarios.

Key Deliverables:
- 24-hour demand-supply curves.
- Heatmaps of weekly undersupply patterns.
- Calculation of additional driver-hours needed.
- Week 15 projections with demand/supply adjustments.

---

📂 Repository Structure
/data
  ├── demand_data.csv       # Ride requests, unfulfilled rides, timestamps
  ├── supply_data.csv       # Driver availability, online hours, efficiency metrics
/scripts
  ├── 01_data_cleaning.R    # Handles duplicates, missing values, datetime formatting
  ├── 02_analysis.R         # Calculates fulfillment rates, undersupply flags
  ├── 03_visualizations.R   # Generates all plots (line charts, heatmaps, bar charts)
  └── 04_projections.R      # Simulates Week 15 scenarios
/output
  ├── plots/                # Saved visualizations (PNG/PDF)
  └── results/             # CSV tables with gap analysis and projections

---

🛠️ Dependencies
- R (v4.3.0+)
- R Packages:
  - tidyverse (data wrangling)
  - lubridate (datetime handling)
  - ggplot2 (visualizations)
  - skimr (data summary)

Install all packages with:
install.packages(c("tidyverse", "lubridate", "ggplot2", "skimr"))

---

🚀 How to Run
1. Clone this repository.
2. Place raw data in /data folder.
3. Run scripts sequentially:
   - 01_data_cleaning.R
   - 02_analysis.R
   - 03_visualizations.R
   - 04_projections.R
4. Find results in /output.

---

🔍 Key Findings
1. Critical Gaps:
   - Early Morning (2AM–8AM): 320+ additional driver-hours needed.
   - Evening Rush (6PM–11PM): 150–200 driver-hour deficit.
2. Fulfillment Rates:
   - Current: 36.2%
   - Projected (Week 15): 27.8% without intervention.
3. Worst-Performing Hours:
   - 6AM (367.5h gap), 4AM (323.8h gap).

---

📈 Recommendations
1. Incentivize Peak-Hour Drivers:
   - A/B test bonus pay for 2AM–8AM shifts.
2. Dynamic Pricing:
   - Surge pricing to balance demand during undersupply.
3. Recruitment Targets:
   - Prioritize driver onboarding for Week 15 demand surge.

---

📜 License
MIT License. Data is proprietary to Jeeny.

---

📧 Contact
For questions, email: [hasanhejleh@gmail.com]
