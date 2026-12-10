# Product

<!-- impeccable:product-schema 1 -->
<!-- Written from CLAUDE.md and the repository on 2026-12-09. Facts marked (inferred) still need jeri's confirmation. -->

## Platform

web

## Users

- Lecturer and classmates grading or viewing the BINUS COMP6140001 final project (UAS) demo. Most are not data specialists. (inferred: "normies" in jeri's words)
- A shop owner or merchandiser who wants to know which products to suggest, bundle or place together. (inferred: the story the demo tells)
- Visitors open the hosted demo from a link in the report appendix, on a laptop or a phone.

## Product Purpose

BasketIQ shows which products customers buy together, using two years of real invoices from a UK online gift shop (Online Retail II, Dec 2009 to Dec 2011). Success means a non-technical visitor can pick a product and understand the answer in seconds, and a grader can see the full KDD process and the comparison of five algorithms.

## Positioning

The answers come from real co-purchases in 39,734 cleaned baskets, mined by five exact algorithms (Apriori, ECLAT, FP-Growth, RElim, SaM) that were checked to return identical results, and the rules were tested on the following year's orders.

## Operating Context

- Demo is an R Shiny app, hosted on shinyapps.io, that only reads small precomputed files in `results/published/`. No mining, uploads or writes on the server.
- Four pages: Overview, Product Recommendations (main feature), Algorithm Benchmark, Rule Validation.
- Used during a presentation and by graders reading the PDF report.

## Capabilities and Constraints

- Recommendations cover 590 products (pairs with at least 0.5% support on 100% of the data).
- Benchmark: 5 algorithms × 4 data sizes (25 to 100%) × 4 support levels × 5 repeats, measured on one laptop.
- Hold-out: 883 rules from 2009-10, 758 held up in 2010-11.
- Data stops in December 2011. Future work: live sales data and retraining on a schedule.
- Terms used in the UI: support, confidence, lift, baskets together, mining time, memory added, held up.

## Brand Commitments

- Name: BasketIQ. Logo file: `www/basketiq.svg`. Tagline in `config/branding.R`.
- A light/dark toggle in the header. No settings page.

## Evidence on Hand

- `results/published/` (benchmark, dataset, recommendations, holdout). Product names come from the dataset.
- No testimonials, customers or business results exist. Do not invent any.

## Product Principles

1. Answer first, explanation second: every page leads with one plain sentence.
2. Plain words over jargon; each metric is explained where it appears.
3. Every number shown comes from the published results, never made up.
4. Works on a phone as well as a laptop.
