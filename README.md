# IPSA Total Spend MP Expenses Audit Report

IPSA MP Total Spend audit expense quarto website report: data wrangling, budget validation, rule-based audit-risk prioritisation, llm-based audit-risk prioritisation and cross-validation between the two. Unit testing and sensitivity analysis highlight within-data model risk. 

File structure of Repo:
```
├── _quarto.yml              # Project configuration (multi-page site)
├── index.qmd                # Data wrangling and initial QA
├── llm_audit.qmd            # Cross-validation (llm vs mechanistic model), sensitivity analysis of rule-based audit model.
├── test_log.qmd             # Example test log page, unit test for key over_by() function.
├── tot_spend_import.R       # Import and bind .csv Total Spend (FY2010-2026) for ISPA website.
├── renv.lock                # R package version log 
```
