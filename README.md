# SEB-AML-Assignment
Data cleaning &amp; visualization for SEB AML Transaction Monitoring (R + ggplot2)


# SEB AML – Transaction Monitoring Assignment (R)

**Author:** Zakarias Larsson  
**Focus:** Data cleaning, quality assessment, and visualizations for AML Transaction Monitoring (TM) at SEB.  
**Tech:** R (`dplyr`, `ggplot2`, `openxlsx`)

---

## What’s inside
- **code/01_cleaning.R** – cleans raw alert data (names, missingness, dates, categories, dedup) and exports `alerts_clean.xlsx`.
- **code/02_visualization.R** – produces the funnel and PEP share charts; saves PNGs and an `analysis_outputs.xlsx`.
- **reports/** – ready-to-open outputs (Excel + figures).
- **docs/validation-notes.md** – qualitative validation checklist (business rationale, data lineage, backtesting).

## How to run (5 minutes)
1. Clone the repo and open R/RStudio.
2. Install packages (first run only):
   ```r
   install.packages(c("openxlsx","dplyr","tidyr","ggplot2"))
