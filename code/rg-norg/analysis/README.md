<!-- This file explains the data structure and the analysis procedure. -->
# Materials for Random Generation is What Comes to Mind
Please cite as:
Castillo, L., León-Villagrá, P., Falbén, J. K., Chater, N., & Sanborn, A. N. (2026). Random generation is what comes to mind in naturalistic settings. *Cognition, 274*, 106554. https://doi.org/10.1016/j.cognition.2026.106554
```
@article{castillo2026RandomGenerationWhat,
  title = {Random Generation Is What Comes to Mind in Naturalistic Settings},
  author = {Castillo, Lucas and León-Villagrá, Pablo and Falbén, Johanna K. and Chater, Nick and Sanborn, Adam N.},
  date = {2026-09},
  journaltitle = {Cognition},
  shortjournal = {Cognition},
  volume = {274},
  pages = {106554},
  issn = {00100277},
  doi = {10.1016/j.cognition.2026.106554},
  url = {https://linkinghub.elsevier.com/retrieve/pii/S0010027726001216},
  urldate = {2026-05-06},
  langid = {english}
}
```
# Installation
The project ran on R version 4.3.3. It uses the `renv` for reproducible environments (see [here](https://rstudio.github.io/renv/articles/renv.html)). To get started: 

1. Open RStudio making sure R 4.3.3 is running (you can change which version of R is used in Tools > Global Options > General). 
1. To install packages from source that need compilation, you might need to install [RTools 43](https://cran.r-project.org/bin/windows/Rtools/rtools43/rtools.html) if on Windows or Xcode and a Fortran compiler if on macOS (see [here](https://cran.r-project.org/bin/macosx/tools/)).
1. Open the `rg-norg.Rproj` file with RStudio.
1. Rstudio will detect that it is a 'renv' project, and download and install `renv` for you. Otherwise, run `source("renv/activate.R")` on the console (making sure the working directory is this folder). 
1. You can run `renv::restore()` in the console to install the packages needed. It will install the same versions we used. These will go in a separate folder (thus not affecting your other projects).

## Troubleshooting
The first step would be making sure that the R version you are using is 4.3.3. 

Should you encounter an issue installing a package (e.g. rlang version 1.1.7), we suggest installing a similar version manually by using `renv::install(package@version)` (e.g. `renv::install("rlang@1.1.6")`); then continuing with `renv::restore()` but ignoring the problematic package(s) by using the `exclude` argument (e.g. `renv::restore(exclude=c("rlang"))`). Know that the convention in R package development is to name versions as major.minor.bugfix, so that version 1.5.0 and 1.6.0 are more dissimilar than 1.5.0 and 1.5.1. Once most packages have been installed with `renv::restore()` and problematic packages have been installed manually as described, the environment should be *mostly* identical to ours (which is not ideal but better than nothing). 

Alternatively, you might want to install only the problematic packages in a "verbose" way (`renv::install("rlang@1.1.7", verbose=T)`), which should help diagnose the issue better. 
# Project Structure
Analyses files are in the root of the project, and can be divided into: 

- Analyses files (starting from 0-2). Pipeline for "Analysis" section. 
- Modelling files (starting with S). Pipeline for "Computational Modelling" section (requires Analyses files to have run). 
- Plotting files (starting with P). Run to generate plots (some plots are made elsewhere if convenient). 
- Utility files (starting with U). Quick reporting analyses are made here. 

There's also the following folders:

- `data/`
  - `raw/`. This has files as we obtained them from the server. There's `tables/`, which contains the SQL tables (as `.csv`), and `uploads/`, which contained the audio files (which we can't share), both for the practice audio and the experimental task. We automatically transcribed audios using `whisper` (`data/transcribe.ipynb`), which transformed these audio files into .csv files. These were later manually checked by a human and when corrected placed in a `DONE/` folder inside `data/raw/`. Finally, the `clean_transcriptions.ipynb` merged everything into `data/raw/rg_values.csv`.
  - `processing/` and `clean/`. These has files after being processed by `0.process_data.R` and `1.exclusions.R`. If you want to use our data, you probably want the `.csv` files in `clean/` (there's a readme there describing data files more in detail). 
  - `rdata/`. When processing the R code will also set some variables as factors, etc. (information which can't be saved on a .csv), and so we save `.rds` files here. 
  - `plot_data/`. If data is useful for plotting, it might be saved here for convenience. 
- `output/`. Code output goes here.
  - `descriptives/` has the results from analyses (files 0-2)
  - `plots/` has the plots from files starting with P (and others, if it's more convenient to plot that way)
  - `modelling/` saves simulations, and ABC outputs. 
- `renv/` has the things `renv` needs to work. 
- `src/` contains some functions. 

## Notes
Many files in the project have the following lines of code
```
library(glue)
source("src/utils.R")
experiment <- which_experiment()
```

These mean that putting a 1 or a 2 in between parenthesis in the last function (i.e., `which_experiment(1)`) will run the code for experiments 1 or 2 directly. 
This is implemented so that experiment can be passed from command line, e.g.
```
Rscript 2c.run_descriptives.R 1
```
which would run the file for experiment 1 (this is how it was done with HPC). 


