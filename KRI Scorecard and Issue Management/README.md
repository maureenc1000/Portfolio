# KRI Scorecard and Issue Management: Power BI Risk Reporting

A Power BI dashboard for tracking key risk indicators (KRIs), data quality, and open issues across business units. Built with synthetic data to demonstrate risk and compliance reporting.

## Audience and purpose
Risk and compliance stakeholders who need a monthly view of which KRIs are breaching threshold, whether submissions are complete, and which issues are open, past due or aging.

## Data
Synthetic sample data: 17 KRI metrics tracked monthly across 6 business units (Corporate - Finance, Corporate - Information Security, Corporate - Risk & Compliance, Corporate - Technology, Lending, Payments), with monthly submissions and 11 open issues linked to 6 risk categories.

## Key results
- 17 KRIs tracked for the current month: 2 in breach (Red), 7 Amber, 7 Green, 1 with no data submitted
- Drill-through from the scorecard to a monthly trend line and owner-provided explanations for any single metric
- Data quality checks flag 9 exceptions (unmapped business units, duplicates, late submissions, missing values) and any month-over-month change over 50%, so owners can confirm before publishing
- Issue tracker: 11 open issues, 10 past due, averaging 317 days open, linked to risk categories including third-party risk and regulatory compliance

## Dashboard
4 pages (open `KRI_Scorecard_and_Issue_Management.pbix` in Power BI Desktop, or see `screenshots/`):
1. **KRI Scorecard** - RAG status by metric, filterable by month and business unit
2. **Metric Detail** - drill-through trend and owner commentary for a single metric
3. **Data Quality** - exception counts by type, missing submissions, and large month-over-month changes needing confirmation
4. **Optro Issues** - open and past-due issue counts by severity, business unit and linked risk

## Files
| File | What it is |
|---|---|
| `KRI_Scorecard_and_Issue_Management.pbix` | The Power BI report |
| `screenshots/` | Screenshot of each report page |

## Tools
Power BI, DAX

## Context
A self-directed project demonstrating KRI and risk-exception reporting, built with synthetic data.
