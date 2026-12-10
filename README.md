# Association Rule Mining Algorithms for Market Basket Analysis

This R Shiny research project discovers co-purchase patterns in Online Retail II, compares five exact frequent itemset algorithms under matched conditions, and measures whether frozen discovery rules persist in a later period. It uses StockCode as the product identifier and the invoice as the basket. Retail outputs include cross-sell candidates, bundles, related product placement and inventory coordination evidence.

The [measured research summary](results/reports/research-summary.md) records the completed 60-run pilot and full temporal evaluation. The 240-run default grid is available for additional experiments.

## Start on Windows

Install 64-bit R and the version of Rtools listed for your R release. The project was developed with R 4.6.1, Rtools 4.5 and fim4r 1.8. R 4.5 or newer is required by this project. Use R 4.6.1 for the closest match to the supplied lockfile. [R for Windows](https://cran.r-project.org/bin/windows/base/) · [Rtools](https://cran.r-project.org/bin/windows/Rtools/)

Open PowerShell in the project folder. If `Rscript` is on PATH, run the following.

```powershell
Rscript scripts/install_packages.R
Rscript scripts/download_dataset.R
Rscript scripts/prepare_dataset.R
Rscript -e "shiny::runApp('.', launch.browser=TRUE, host='127.0.0.1')"
```

If PowerShell cannot find R, set `RSCRIPT_EXE` to your installation and invoke it explicitly. The path below is an example for the version used to develop the project.

```powershell
$env:RSCRIPT_EXE = 'C:\Program Files\R\R-4.6.1\bin\Rscript.exe'
& $env:RSCRIPT_EXE scripts/install_packages.R
& $env:RSCRIPT_EXE scripts/prepare_dataset.R
.\start_app.bat
```

`start_app.bat` searches `RSCRIPT_EXE`, `R_HOME`, PATH, and installations under Program Files. It verifies dependencies before starting Shiny and opens the app at a local loopback address.

**VS Code.** Open the project folder and use the same PowerShell commands in the integrated terminal.

**RStudio.** Set the working directory to the project folder. Run the following in the R console, or open `app.R` and choose **Run App** after setup.

```r
source("scripts/install_packages.R")
source("scripts/prepare_dataset.R")
shiny::runApp(".", launch.browser = TRUE, host = "127.0.0.1")
```

### Dependencies and reproducibility

The installer places packages under `.runtime/library`. It installs CRAN dependencies and then builds `fim4r` from an upstream source archive. Windows requires Rtools for that build. The installer checks the five native entry points and prints missing dependencies on failure.

```powershell
Rscript scripts/restore_environment.R
```

Use `restore_environment.R` for the versions recorded in `renv.lock`. If the default CRAN mirror is slow or inaccessible, set `MBA_CRAN` and retry installation. If automatic fim4r download fails, download its source archive from the author or the arules-maintained mirror, then set `MBA_FIM4R_SOURCE` to the local archive. [Borgelt's fim4r distribution](https://borgelt.net/fim4r.html) · [arules fim4r interface and installation](https://michael.hahsler.net/arules/reference/fim4r.html)

Run `Rscript scripts/snapshot_environment.R` after intentionally changing dependencies to update the lockfile from the installed versions.

```powershell
$env:MBA_CRAN = 'https://cran.r-project.org'
$env:MBA_FIM4R_SOURCE = 'C:\Downloads\fim4r_1.8.tar.gz'
Rscript scripts/install_packages.R
```

For an Rtools build error, check the Rtools version, close R sessions using the project packages, and run `R CMD config CC` from a terminal where R and Rtools are available. Set `RTOOLS45_HOME` if Rtools 4.5 was installed outside its standard directory. Use the compiler and incomplete-package messages from the install output to diagnose the failure.

### Dataset download and manual loading

Daqing Chen's **Online Retail II** contains 1,067,371 invoice lines for a UK giftware retailer from December 2009 to December 2011. It includes wholesale customers and missing customer identifiers. UCI distributes the workbook under CC BY 4.0. [Dataset page and license](https://archive.ics.uci.edu/dataset/502/online+retail+ii) · [Dataset DOI](https://doi.org/10.24432/C5CG6D)

The automatic loader uses the official UCI ZIP and can retry with the official direct XLSX endpoint. For manual loading, extract the workbook as `data/raw/online_retail_II.xlsx`, upload it in Dataset Explorer, or pass its path to the preparation script.

```powershell
Rscript scripts/prepare_dataset.R 'C:\Downloads\online_retail_II.xlsx'
```

Preparation writes a source hash, raw and selected date ranges, a line-by-line cleaning reconciliation and the excluded StockCode inventory to `data/processed/`. The raw workbook and generated data caches are ignored by Git.

## Free deployment on an Oracle Cloud VM

The full app runs in Docker with WebSocket support and a persistent volume for new experiments. Oracle Always Free includes the Ampere A1 Flex shape within the free quota in your home region, subject to available capacity. Oracle can reclaim idle free instances. [Always Free resources](https://docs.oracle.com/en-us/iaas/Content/FreeTier/freetier_topic-Always_Free_Resources.htm)

### Create the VM

1. Create an [Oracle Cloud Free Tier account](https://www.oracle.com/cloud/free/) and sign in. Oracle may ask for payment card verification during signup. Keep the tenancy on Free Tier. [Free Tier documentation](https://docs.oracle.com/en-us/iaas/Content/FreeTier/freetier.htm)
2. In the Oracle console, create a compute instance. Choose an Always Free eligible Ubuntu ARM image and `VM.Standard.A1.Flex`. Use up to **2 OCPUs and 12 GB RAM total** within your free quota. Assign a public IPv4 address and use an SSH public key you control. [Creating an instance](https://docs.oracle.com/en-us/iaas/Content/Compute/Tasks/launchinginstance.htm)
3. Keep SSH ingress limited to your IP. Allow inbound TCP 80 and 443 in the cloud network rules and any host firewall. These ports serve HTTPS and certificate validation. The app's port 10000 stays inside Docker.

### Upload and start BasketIQ

Use the prepared Docker ZIP. It includes the Online Retail II workbook, matching prepared data, three benchmark jobs, one hold-out job, and the locked source archive for fim4r. To create a new copy from this project with the current results, run `Rscript --vanilla deploy/bundle.R .runtime/basketiq-docker` from the working project and zip that new folder's contents.

Upload the ZIP to your Ubuntu VM using SCP. In PowerShell, replace `YOUR_VM_IP` with the actual public IPv4 address.

```powershell
scp .runtime/basketiq-docker.zip ubuntu@YOUR_VM_IP:~/
ssh ubuntu@YOUR_VM_IP
```

On the VM, install Docker and extract the bundle.

```bash
sudo apt-get update
sudo apt-get install -y docker.io docker-compose-v2 unzip
sudo systemctl enable --now docker
mkdir -p ~/basketiq
unzip ~/basketiq-docker.zip -d ~/basketiq
cd ~/basketiq
sudo docker run --rm -it caddy:2.11-alpine caddy hash-password
cp .env.example .env
chmod 600 .env
```

Set `BASKETIQ_HOST` in `.env` to the public IPv4 address or an existing DNS name pointing to it, without a scheme or port. Set `BASKETIQ_PASSWORD_HASH` to the printed hash and keep it inside single quotes so Docker Compose preserves dollar signs. Share the username and original password privately with your evaluators. Caddy handles HTTPS and WebSocket forwarding. [Caddy authentication](https://caddyserver.com/docs/caddyfile/directives/basic_auth) · [Let's Encrypt IP certificates](https://letsencrypt.org/2026/03/11/shorter-certs-certbot)

```bash
sudo docker compose up -d --build
sudo docker compose ps
sudo docker compose logs --tail=100 proxy
```

Open `https://YOUR_VM_IP/`, or the configured hostname, and confirm the application loads. Overview should show **39,734 baskets** and Hold-out Validation should show **758 of 883 stable rules**. Run a small five-way grid in Development mode to verify that the VM can mine and save new results.

The app volume holds uploads, prepared data, job history, and presets across restarts. Caddy uses a separate volume for its certificate state. Keep the VM, its address, and these volumes for the duration of the submission. The saved results retain their original hardware metadata. New runs record the VM's environment.

### Local container check

Run these from the extracted bundle with Docker available.

```powershell
docker build -t basketiq .
docker run --rm -p 127.0.0.1:10000:10000 -v basketiq-state:/var/lib/basketiq basketiq
```

Open [http://127.0.0.1:10000](http://127.0.0.1:10000). Building the source checkout without a seed starts the app with an empty dataset. Use **Dataset Explorer → Prepare dataset** to download the workbook.


## BasketIQ demo app

BasketIQ is the Shiny demo for this project. It has four pages and only reads the small, git-tracked files in `results/published/`. It never mines, uploads or writes anything, so every visitor gets their own session and the app can be hosted as is.

| Page | What it shows |
| --- | --- |
| Overview | The problem, dataset numbers (baskets, products, date range), the KDD steps and the cleaning steps |
| Product Recommendations | Pick a product by name and see what is bought with it, ranked by confidence, lift or baskets together |
| Algorithm Benchmark | Speed, memory and scalability (25% to 100% of the data) of Apriori, ECLAT, FP-Growth, RElim and SaM |
| Rule Validation | Rules found in 2009-10, frozen, and checked on 2010-11 |

The header has a dark-mode toggle; the browser remembers it. The product name, tagline and logo path are configured in `config/branding.R`.

To refresh what the app shows after new lab runs, run the benchmark and hold-out scripts, then publish:

```powershell
& "C:\Program Files\R\R-4.6.0\bin\Rscript.exe" scripts/publish_results.R
```

This writes `results/published/benchmark/`, `dataset/`, `recommendations/` (one-product rules from 100% of the data at the lowest support, with product names) and `holdout/`.

## Project layout

```text
app.R, global.R, start_app.bat    Shiny entry points
config/                          Cleaning, default grid, smoke, and hold-out settings
R/                               Data, mining, evaluation, rule, and reporting functions
modules/                         BasketIQ shell, shared helpers, and the four page modules
scripts/                         Setup, preparation, CLI experiments, tests, and report
tests/testthat/                  Unit and integration tests
data/{raw,processed,transactions}/
results/{benchmarks,holdout,charts,reports}/
results/published/                Small result files the demo app reads (tracked by git)
www/                             Dashboard styles, navigation script, and SVG brand mark
renv.lock                        Recorded R dependencies
```

## References

- Agrawal, R., & Srikant, R. (1994). Fast algorithms for mining association rules. *Proceedings of the 20th International Conference on Very Large Data Bases*, 487–499. [VLDB paper](https://www.vldb.org/conf/1994/P487.PDF)
- Han, J., Pei, J., & Yin, Y. (2000). Mining frequent patterns without candidate generation. *Proceedings of ACM SIGMOD 2000*, 1–12. [ACM DOI](https://doi.org/10.1145/342009.335372)
- Chen, D. (2012). *Online Retail II* [Dataset]. UCI Machine Learning Repository. [Dataset DOI](https://doi.org/10.24432/C5CG6D)
- Borgelt, C. (2012). Frequent item set mining. *WIREs Data Mining and Knowledge Discovery, 2*(6), 437–456. [DOI](https://doi.org/10.1002/widm.1074) · [fim4r implementation](https://borgelt.net/fim4r.html)
- Package documentation. [arules](https://michael.hahsler.net/arules/) · [arulesViz](https://michael.hahsler.net/arulesViz/) · [Shiny](https://shiny.posit.co/r/reference/shiny/latest/) · [bslib](https://rstudio.github.io/bslib/) · [callr](https://callr.r-lib.org/) · [ps memory counters](https://ps.r-lib.org/reference/ps_memory_info.html) · [renv](https://rstudio.github.io/renv/)
