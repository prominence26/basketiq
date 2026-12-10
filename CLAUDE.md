# BasketIQ: project guide and next steps

Market basket analysis on Online Retail II, built in R + Shiny, for the BINUS COMP6140001 final project (UAS).

## Working rules

- Explain first. jeri wants to understand a problem before it gets fixed.
- Ask before any code change. Get a clear yes for each change.
- Do not commit or push unless asked.

## Assignment (UAS)

- Apply the full KDD process (selection, preprocessing, transformation, mining, evaluation).
- Compare at least 5 models. We use five exact frequent-itemset algorithms: Apriori, ECLAT, FP-Growth, RElim, SaM.
- Choose evaluation metrics and justify them.
- Graded deliverable is a PDF report:
  - Ch1 Introduction (15)
  - Ch2 Theory (15)
  - Ch3 Methods (20)
  - Ch4 Implementation & Evaluation (20)
  - Ch5 Conclusion (15). Include the limitation that the data is from 2009 to 2011, and the future work of connecting to live sales data and retraining on a schedule.
  - Ch6 Appendix (15): public, no-login links to the slides, the dataset and the source code.
- jeri also wants a hosted Shiny demo.

## Decisions

- Stack stays R + Shiny. Hosting is on shinyapps.io.
- Split the project into two parts:
  - **Lab:** mining and benchmarks run locally and save small result files that are committed to the repo.
  - **Demo app:** only reads those precomputed results. No mining on the server.
- The app shrinks from 16 pages to 4:
  1. Overview
  2. Product Recommendations (the strongest page today)
  3. Algorithm Benchmark
  4. Rule Validation (hold-out stability)
- No Settings page. The theme toggle stays in the header.

## Next steps, in order

1. **Fix the lab**
   - `benchmark_summary` in `R/benchmarking.R` crashes because of an integer/double mismatch in `itemset_count`.
   - The empty-results freeze: with no saved benchmark, `iq_benchmark_choices` in `modules/research_lab.R` errors and the whole UI stalls.
   - Make the dataset download robust (UCI is slow and the script leaves a 0-byte file), and support the Kaggle CSV path.
   - The rare-item filter does nothing.
   - Time only the mining step.
   - Measure the memory each algorithm adds.
   - Run all 4 sizes (25/50/75/100%) with repeats, and report medians.
   - Handle the random "could not start R" worker crashes. 2 of 60 pilot runs hit this.
   - Commit the results.
2. **Shrink the app** to the 4 pages above:
   - Use per-session state instead of shared global state.
   - Remove uploads and the unchecked file-path read.
   - Show product names instead of StockCodes.
   - Explain the jargon (support, confidence, lift, leverage, conviction, memory/RSS, stable vs unstable).
3. **Deploy** to shinyapps.io straight from the repo, without the deploy ZIP.
4. **Write** the report and slides.

## Local setup (jeri's Windows PC)

- Repo: `D:\Projects\DM\basketiq`. Packages are in `.runtime/library` inside the project.
- R 4.6.0 is at `C:\Program Files\R\R-4.6.0`. It is not on PATH, so call `Rscript.exe` by its full path.
- Rtools 4.5 is at `D:\rtools45`. Put large installs on D:, because C: is low on space.
- Dataset: UCI was too slow, so we used the Kaggle mirror (mashlyn/online-retail-ii-uci). It is a single CSV that was converted to the two-sheet `data/raw/online_retail_II.xlsx` (split at row 525,461). It has 1,067,371 rows, and cleaning gives 39,734 baskets.
- Start the app: double-click `start_app.bat`, or run:

  ```powershell
  cd D:\Projects\DM\basketiq; & "C:\Program Files\R\R-4.6.0\bin\Rscript.exe" -e "shiny::runApp('.', port=3838, launch.browser=TRUE, host='127.0.0.1')"
  ```

  To stop it, press Ctrl+C or close the window.
