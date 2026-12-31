# Data Analyst Wrapped

**One year. Thousands of keystrokes. Questionable amounts of coffee.**

Did SQL take over your summer? Did you really leave Stata behind after graduation? And how many of your files did you last save after midnight?

Data Analyst Wrapped turns local file metadata into **six shareable cards about your year in code**. It works with scripts, notebooks, queries and reports, including projects that never made it into Git.

Built with R. No account, Git history or source code upload required.

[Try the demo](#try-the-demo) · [Use your own files](#use-your-own-files) · [Privacy](PRIVACY.md) · [How to interpret your results](#how-to-interpret-your-results)

## Try the demo

1. [Download the ZIP](https://github.com/celestealejandra/data-analyst-wrapped/archive/refs/heads/main.zip) and extract it, or clone this repository.
2. Open R or RStudio. Set your working directory to the folder containing `wrapped.R`. In RStudio, use **Session → Set Working Directory → Choose Directory**.
3. Run these commands in the R console.

```r
# Install once
install.packages(c("tidyverse", "lubridate", "scales", "knitr", "fs"))

# Generate your first Wrapped
source("wrapped.R")
```

Open **`Output/Demo/`** for the six PNG cards. The console also prints a summary and a ranking of languages and formats.

The default run uses a [synthetic 2026 inventory](examples/archivos_demo.csv). It leaves your project folders untouched. For the full demo year, expect **360 eligible code files**, **7 formats**, **169 days with recorded modifications** and **a 12-day streak**. R leads with 143 files. If the selected year is still in progress, the analysis stops at today's date.

## What's in your Wrapped?

Each card is a 1080 × 1350 px PNG in portrait format.

| Card | What it shows |
| --- | --- |
| 01 · Top formats | Up to seven languages and formats ranked by file count |
| 02 · Coding calendar | Daily counts of files last modified on each date |
| 03 · Coding clock | The distribution of last saves across 24 hours |
| 04 · Monthly evolution | How the mix of languages and formats changed by month |
| 05 · Source comparison | The share of each format within each source |
| 06 · Potential charts | An estimate of how many files might be exported visualizations |

The demo has one source, so card 05 shows one bar. Give each project folder its own name to compare, for example, coursework with personal projects.

## Use your own files

Run this once from the repository root to create your local settings.

```r
file.copy("config.example.R", "config.R", overwrite = FALSE)
```

Edit `config.R`. The script uses this file whenever it exists. Keep your personal paths here and leave [config.example.R](config.example.R) as the public template.

### Choose your folders carefully.

Select directories containing your own projects, such as coursework, research or personal repositories. Scanning your entire user directory may include third-party code, application files and software dependencies, which can distort your results.

### Scan project folders

Set these values in `config.R`. Replace the example paths with folders that exist on your computer. One folder is enough. The setting `carpetas` means folders.

```r
wrapped_year <- 2026
mode <- "folders"

carpetas <- c(
  personal = "~/Documents/Projects",
  academic = "~/Documents/Coursework"
)

privacy_mode <- TRUE
```

On Windows, use forward slashes such as `"C:/Users/YourName/Documents/Projects"`. Choose separate folders. The extractor rejects duplicate roots and folders nested inside another selected root.

Save the configuration and run `source("wrapped.R")` again. **Your cards are in `Output/Private/`.** The main script calls [the extractor](extraer_inventario.R) automatically. It skips common dependency folders such as `.venv`, `node_modules`, `renv` and `.git`.

### Import existing inventories

Use this option to combine file lists from several computers. Create an `Input/` folder in the repository root and put only your inventory CSVs there. Every CSV in the folder is read.

```r
# In config.R
mode <- "csv"
input_dir <- "Input"
backup_sources <- c("backup")  # For archivos_backup.csv
```

Source names come from filenames. The prefixes `archivos_`, `files_` and `inventory_` are removed. For example, `files_home.csv` becomes `home`. Use distinct names. Leave `backup_sources <- character()` if you have no backups.

| CSV format | Columns |
| --- | --- |
| Original inventory | `Name`, `FullName`, `Extension`, `Length`, `CreationTime`, `LastWriteTime` |
| Reduced inventory | `file_id`, `Extension`, `Length`, `CreationTime`, `LastWriteTime`, `probable_grafico`, optional `dependencia` |

Use extensions with a leading dot, sizes in bytes and timestamps like `2026-09-14 10:30:00`. Local timestamps default to your system time zone. For month-first dates in a particular inventory, set `source_date_orders <- c(home = "mdy")`. The default for non-ISO dates is day first.

To return to the demo, set `mode <- "demo"` and `wrapped_year <- 2026` in `config.R`.

## Privacy and exports

**Private mode is on by default.** Folder scans use names and paths locally to filter and classify files. The extractor does not read the contents of your scripts. Private mode uses generic source labels, hides custom milestones and disables inventory and statistics CSV exports.

Cards can still reveal working patterns. Review them before sharing. Keep your configuration, original inventories and generated results out of Git. The included [.gitignore](.gitignore) helps with untracked files. It cannot remove files already committed.

For local analysis, you can opt into detailed output in `config.R`.

```r
privacy_mode <- FALSE
export_detailed_statistics <- TRUE
export_inventory <- FALSE
```

In folder or CSV mode, this writes cards and 14 summary tables to `Output/Detailed/`, including streaks, weekend activity, file sizes and date quality checks. Source names may appear. Set `export_inventory <- TRUE` separately to save reduced inventories without filenames or paths. They still contain timestamps and sizes.

Rerunning a mode can overwrite its previous cards. Switching privacy settings leaves earlier exports on disk. See [PRIVACY.md](PRIVACY.md) for details.

## How to interpret your results

- **File counts.** A file qualifies if it was created or last modified in the selected year. Backup sources ignore creation dates because copying can reset them. Copies across sources may count more than once.
- **Activity.** Each file contributes at most one last-modification timestamp. A script edited every day for a month and last saved on Friday contributes one observation on Friday. Streaks describe the dates visible in this snapshot. Hours worked and earlier edits cannot be recovered.
- **Formats.** Rankings count files. A Jupyter notebook or Quarto document can contain several languages and is counted once under its format.
- **Charts.** The estimate uses file extensions and keywords in paths. It can miss charts or include unrelated images and documents.

### Supported code and report formats

R, R Markdown, Python, Jupyter, Stata, SQL, Quarto, Julia, SAS, MATLAB, JavaScript, TypeScript, Scala, Java, C++, C, Shell, PowerShell, Rust, Go and DAX. See the extension dictionary in [wrapped.R](wrapped.R).

## Contributing

Found a missing extension or a date format that fails? [Open an issue](https://github.com/celestealejandra/data-analyst-wrapped/issues) with your operating system, R version and a small synthetic example. Remove real paths, client names and private data from error messages.

To run the [CSV privacy regression test](tests/privacy.R), use a terminal at the repository root after installing the dependencies.

```sh
Rscript --vanilla tests/privacy.R
```

## License

[MIT](LICENSE) © 2026 Celeste Díaz

**Made by a data analyst, for data analysts.**
