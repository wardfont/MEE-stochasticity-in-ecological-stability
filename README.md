#  The Role of Stochasticity in the Quantification of Ecological Stability: Code and Data

This repository contains the necessary code to reproduce the results presented in the research article. The data for the case study cannot be freely shared. It can be shared with permission from the relevant authorities: please contact Leen Govaere at Agentschap Natuur en Bos, Flanders, and Jérôme Perin at the Service Public de Wallonie, Wallonia. The code contains a reproducible workflow based on the `targets` R package. More info on the package and its syntax can be found [here](https://books.ropensci.org/targets/).

The workflow can be visualised by running the following R code in the root directory:

```R
library(targets)
tar_visnetwork()
```

and can be run using the following R code:

```R
library(targets)
tar_make()
```

All analysis is contained within the `_targets.R` file and the function in the the R-files in the `./R` folder.
