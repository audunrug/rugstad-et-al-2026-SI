# Supporting Information to Rugstad et al. 2026
[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.18391448.svg)](https://doi.org/10.5281/zenodo.18391448)


This repository contains Supporting information, data and code to the manuscript "One One Toolbox, Many Tools: A Practitioner's Guide to Model-Based Ordination for Common Ecological Questions" (Rugstad et al. 2026). 

- Published version: [https://doi.org/10.1111/jvs.70210](https://doi.org/10.1111/jvs.70210)
- Latest open-access preprint: [https://doi.org/10.32942/X2KM2V](https://doi.org/10.32942/X2KM2V)
- [Web version of Supporting information 1](https://audunrug.github.io/rugstad-et-al-2026-SI/supplementary_1_web.html) 
- [Web version of Supporting information 2](https://audunrug.github.io/rugstad-et-al-2026-SI/supplementary_2_web.html) 

## Structure
The repository is organised as follows:
- `supplementary_1.qmd`: Quarto file for rendering Appendix S1
- `supplementary_2.qmd`: Quarto file for rendering Appendix S2
- `references.bib`: BibLaTex refernces for the main manuscript, S1 and S2
- `figures/`: Figures included in the main manuscript
   - `figure_1.pdf`: Produced in Inkscape
   - `figure_2.pdf`: Produced in Inkscape
   - `figure_3.pdf`: Produced in Inkscape 
   - `figure_4.pdf`: Rendered by the script `example_1/ex1_figures.R`
   - `figure_5_adjusted.pdf`: Rendered by the script `example_2/ex2_figures.R`, then manually adjusted in Inkscape
- `example_1/`: Material from Worked Example 1
   - `ex1_figures.R`: Code for generating `figures/figure_4.pdf`. Sources `example_1/ex1_models.R`
   - `ex1_models.R`: Code for fitting the GLLVM models used for the final analysis in Worked example 1.
   - `data/`: Raw data for Worked Example 1
       - `Fernandez et al. 2021_JVS_Data.xlsx`: Raw data from [Fernandez et al. (2021)](https://doi.org/10.1111/jvs.13098). Downloaded from: [https://doi.org/10.6084/m9.figshare.17055563](https://doi.org/10.6084/m9.figshare.17055563)
- `example_2/`: Material from Worked Example 2
   - `ex2_figures.R`: Code for generating initial version of figure 5 (`figures/figure_5.pdf`). Sources `example_2/ex2_model.R`
   - `ex2_model.R`: Code for fitting the GLLVM model used for the final analysis in Worked example 2.
   - `data/`: Raw data for Worked Example 2 ([Mehlhoop et al. 2022](https://doi.org/10.1111/avsc.12673)). Downloaded from: [https://doi.org/10.17605/OSF.IO/6H2VJ](https://doi.org/10.17605/OSF.IO/6H2VJ)
       - `environmental_variables.rda`: R data frame of environmental variables 
       - `species.rda`: R data frame of species observations
  
## Contact
For questions/requests about the Supporting material or the manuscript, please e-mail **audun.rugstad@ntnu.no**
