# {NYCHealth Starter Template}

 {This repository is a collection of boilerplate for creating new NYCHealth organization repositories - use it to get started right! *Replace any text with your own project info and description*}

 {Included: an open source [license](LICENSE) as recommended by the citywide GitHub policy, a `.gitignore` [file](.gitignore) to configure to avoid publishing information that is non-public, and this README file template. See the [Standard Operating Procedures](https://github.com/nychealth/nychealth-github-sop) for more information and links describing these elements.}

 {Use or replace the suggested sections below as needed by your project. **Grateful acknowledgement is made to [NYC Planning Labs](https://labs.planning.nyc.gov/) for most of the contents of this ReadMe file.**}

{Replace this with a screenshot of the application or output.}

## How you can help

In the spirit of free software, everyone is encouraged to help improve this project.  Here are some ways you can contribute.

- Comment on or clarify [issues](link to issues)
- Report [bugs](link to bugs)
- Suggest new features
- Write or edit documentation
- Write code (no patch is too small)
  - Fix typos
  - Add comments
  - Clean up code
  - Add new features

## Requirements

You will need the following things properly installed on your computer.

- [Git](https://git-scm.com/)
- [Node.js](https://nodejs.org/) (with NPM)
- [R](https://www.r-project.org/)
- {Replace this list with the app's dependencies.}

## Local development

- Clone this repo `command`
- Install Dependencies `command`
- Start the server `command`

## Architecture

{"Lay of the land" structure of the codebase, components...}

## Backend services

- **Geosupport API** - Description of this service
- **Service two** - Description of this service
- **Service three** - Description of this service
- {Replace this list with the app's backend service dependencies, or remove if not applicable.}

## Testing and checks

- **Update this list** - with the project's QA/QC rules and any testing information; below are examples only

- **ESLint** - We use ESLint with Airbnb's rules for JavaScript projects
  - Add an ESLint plugin to your text editor to highlight broken rules while you code
  - You can also run `eslint` at the command line with the `--fix` flag to automatically fix some errors.

- **Testing**
  - run `ember test --serve`
  - Before creating a Pull Request, make sure your branch is updated with the latest `develop` and passes all tests

## Deployment

{Description of what type of hosting environment is required, and steps for how you deploy -- e.g `git push dokku master`.}

## Contact us

You can comment on issues and we'll follow up as soon as we can. 
{Other ways to contact can be entered here}

## Communications disclaimer

With regard to GitHub platform communications, staff from the New York City Department of Health & Mental Hygiene are authorized to answer specific questions of a technical nature with regard to this repository. Staff may not disclose private or sensitive data. 







# Cyclosporiasis nowcasting (NYC)

Code and aggregated data to nowcast recently reported cyclosporiasis (CYC) case
counts for New York City, correcting for reporting delay, using the
[baselinenowcast](https://CRAN.R-project.org/package=baselinenowcast) R package.
This repository accompanies a manuscript (in preparation).

<img width="708" height="278" alt="image" src="https://github.com/user-attachments/assets/d5ade21d-1eaa-417a-bcde-f4e7597b70cb" />


## How you can help
In the spirit of free software, everyone is encouraged to help improve this
project. Ways to contribute:
* Comment on or clarify [issues]({link})
* Report [bugs]({link})
* Suggest new features
* Write or edit documentation
* Write code (no patch is too small) — fix typos, add comments, clean up code, add features

## Requirements
You will need the following installed:
* [R](https://www.r-project.org/) (version 4.3 or later)
* The [renv](https://rstudio.github.io/renv/) R package (to restore the exact
  package versions used here)

All other R package dependencies — `baselinenowcast`, `data.table`, `ggplot2`,
`scoringutils`, `officer` — and their exact versions are recorded in `renv.lock`
and installed by `renv::restore()` (below).

## Reproducing the analysis
* Download this repository (Code → Download ZIP, or clone it).
* Open the project in R and restore the recorded package versions:

```r
renv::restore()
```

* Run the analysis scripts (see Repository structure). Start with
  `cyc_nowcast_pipeline.R`, which builds the backtest fit, produces the nowcast,
  and runs the validation. A `set.seed()` at the top fixes the random draws so
  results reproduce exactly. The fit cache (`cyc_fit_cache.rds`) is built
  automatically on first run and is not tracked in the repository.

## Repository structure
* `data/cyc_counts_nyc.csv` — aggregated case counts (see Data)
* `cyc_nowcast_pipeline.R` — reporting-triangle nowcast, validation, and figures
* `cyc_sweep_scale.R` — parameter selection (delay-window sweep)
* `cyc_eda_figures.R` — exploratory figures

## Data
`data/cyc_counts_nyc.csv` — aggregated cyclosporiasis case counts for New York
City, **data as of YYYY-MM-DD**. One row per `(reference_date, report_date)` pair:
* `reference_date` — diagnosis date (specimen collection date)
* `report_date` — date the first positive laboratory result was received
* `count` — number of cases with that reference date and report date

Because reporting accrues over time, these counts are a point-in-time snapshot as
of the date above; the same query run later would differ.

## Contact us
You can comment on issues and we'll follow up as soon as we can.

## Communications disclaimer
With regard to GitHub platform communications, staff from the New York City
Department of Health & Mental Hygiene are authorized to answer specific questions
of a technical nature with regard to this repository. Staff may not disclose
private or sensitive data.
