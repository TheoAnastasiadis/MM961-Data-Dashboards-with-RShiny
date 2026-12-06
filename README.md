# Residue Explorer

Teething toys are assembled from moulded parts on production lines whose machinery is
lubricated so small amounts of this lubricant can be transferred onto the parts. 
A sample of parts made is sent to one of its testing centres where analyst measures the amount of lubricant residue 
left. The spec allows a small amounts and requires in regular reports.

## Functionalities

The main goal is to upload a dataset, pick a product, and get everything required for the report.

- A plot of the results over time, only for the days that product was made.
- Editable thresholds.
- A way of finding points in the original file (row number).
- A way of deciding outliers
- The number of results with exactly zero residue.
- The p-value of the Anderson–Darling test on the results with positive residue.
- A density plot of the results with positive residue.
- Results can be generated for any date range (within the submitted file).

Branding consistent with company spec. Green means good, Red means above threshold.

### Requirements

 - Data format; a date column, and then one column of results per product
 - Thresholds

## Accesibility

Roadmap to full WCAG 2.2 at level AA;

- Use accessibility enforcing components
- Decide on correct screen reader output for plots
- Rework conventions

## Posible additions (next versions)

- Persistency (retrieve results from previous runs, deduplicate, inspect trends)
- Shareable Results
- Authenitcation & Authorization (view only accounts, edits only with a priviledged `analyst` role)