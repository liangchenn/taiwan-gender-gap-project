# Gender Gap Among High-Skilled Labor: Evidence from Taiwanese Physicians

This research investigates gender disparities in productivity and earnings within the physician labor market in Taiwan, leveraging comprehensive administrative data from the National Health Insurance (NHI) system spanning 2000 to 2020. By constructing a monthly physician-level panel, the study examines how institutional sorting and task-level performance jointly shape the gender pay gap.

## Research Overview
The study documents a raw gender wage gap of 26% and a 60% productivity gap among physicians. Using a joint decomposition framework, total output is separated into case volume and case performance to quantify the impact of observable characteristics, hospital effects, and individual heterogeneity.

## Key Findings
* **Institutional Sorting:** Nearly the entire productivity gap is explained by the interaction of case volume and hospital assignment. Female physicians are disproportionately placed in hospitals with systematically lower patient volumes, which directly drives lower overall output.
* **Performance Parity:** Differences in case performance (value generated per patient encounter) between male and female physicians are minimal.
* **Productivity Drivers:** The core of the productivity gap lies in how much physicians are able to work (patient load) rather than how well they perform per case.

## Methodology
The empirical strategy combines two major approaches in labor economics:
* **AKM Framework:** A multi-way fixed effects model used to separate the contributions of individual heterogeneity and institutional assignment.
* **Task-Level Decomposition:** Inspired by the within-firm perspective, this method distinguishes between the quantity of work performed (case volume) and the performance per unit of work (case performance).

## Data Summary
The analysis relies on a matched employer-employee dataset linking the universe of physicians in Taiwan to every medical service provided over two decades.
* **NHI Point System:** Productivity is measured using standardized "NHI points," providing a consistent metric across different institutions and specialties.
* **Sample Construction:** The panel includes Western medicine physicians aged 20 to 45, tracking monthly labor outcomes and career trajectories.

## Decomposition Results (Log Scale)
| Component | Total NHI Points | Case Volume (N) | Case Performance (CP) |
| :--- | :--- | :--- | :--- |
| **Hospital (Firm) FE** | -0.08  | -0.21  | +0.12  |
| **Individual FE** | -0.25  | -0.15  | -0.09  |
| **Observables** | -0.18  | -0.02  | -0.16  |
| **Total Gap** | -0.51  | -0.38  | -0.13  |

## Author
Liang-Cheng Chen, National Taiwan University, 2025

## File Structure

```
.
├── data               
│   ├── output/        <- ouput data
│   ├── processed/     <- processed/intermediate data 
│   └── raw/           <- raw data
├── Makefile           <- Makefile for commands
├── notebooks/         <- analysis notebooks
├── outputs/           <- output files/plots/report
├── README.md          <- this intro readme
├── references/        <- reference doc/data/codes
├── scripts/           <- all scripts go to here
├── src/               <- library/utility/codes
└── paper-draft.pdf    <- resulted paper

```