# BST260 Final Project Proposal

### Scientific Questions

The datasets analyzed in this project include CDC Firearm Mortality,
RAND Gun Legislation, and CDC Homicide Mortality. The research
investigates whether the firearm mortality rate (death counts per
100,000 total population, adjusted for population size and age
distribution of each state) in the United States from 2014 to 2024 is
associated with the number of restrictive and permissive legislative
changes. The three datasets provide information on the population within
50 states and special district of the United States. This project
combines my passion for detective fictions and statistics. Additionally,
regions in the United States have yet to reduce gun violence, which can
have severe negative impacts on the lives of children and young adults.
Inspired by regression methods for analyzing mortality data ([Ilic et
al. 2022](#ref-Ilic2022)) and tabular foundation models for predictions
based on tabular inputs ([Brima and Atemkeng 2026](#ref-Brima2026)), as
well as my conversations with research mentors over the semester, I will
use linear models for inference / association and a TabICL model for
prediction.\

### Background

A permissive legislative change is defined as a new law that makes
accessing or using firearms easier compared to the status quo. A
restrictive legislative change is a new law that renders accessing or
using firearms more difficult compared to the status quo. The dataset
gives an effect label (“Permissive” or “Restrictive”) to each LawID (a
unique code for each law in the dataset), and no LawID misses an effect
label. This allows us to obtain the number of permissive and restrictive
laws in each year, which are non-negative integers.\
The continuous, numeric outcome variable is the average firearm
mortality rate in the United States each year. Given that the rates were
adjusted for population size of each state, it makes sense to calculate
the overall rate in the U.S. for each year by averaging the state rates.
We can also first solve for population size of each state by dividing
the number of deaths by the death rate. Then, we can use the total
number of deaths in a given year divided by the total population size
that year to obtain the overall death rate. Since there is missing data
before 2014, and considering the timeliness of the data, the analysis is
restricted to 2014 to 2024. The years are unique, integer values.\
Based on the murders dataset, Michigan and Georgia are in the top 10
lists for both murder rate (murder counts per 100,000 population) and
state population as a proportion of the total U.S. population.
Therefore, the two states can have a large impact on the overall murder
rate of the U.S. Given that many murders are committed using firearms,
the project plans to take a closer look at the potential association
between the number of permissive and restrictive legislative changes,
firearm mortality rates, and homicide mortality rates. For comparison
purpose, the murder rate is also a continuous, floating point variable.
States are coded as factors for graphing in R.\
Potential confounders that may associate with both firearm (murder)
mortality rate and the number of gun legislative changes include firearm
ownership, economic condition, demographic characteristics (for example,
proportions of biological sex at birth), and political climate.

The two motivating articles for this proposal are cited as ([Brima and
Atemkeng 2026](#ref-Brima2026)) and ([Ilic et al. 2022](#ref-Ilic2022)).

------------------------------------------------------------------------

AI use: The AI model used is the OpenAI GPT-6 Luna in the Harvard
Sandbox. Prompts: is there any way to indicate who this is addressed to
in the YAML header in a qmd file (learned that I can add a recipient in
the YAML header). What does it mean to structure text in a .qmd file
using “Markdown”, and whether Markdown just means using \# (used \# and
separators for multiple paragraphs); How to resolve errors with
converting .nbib files to BibTeX, where to find find citation keys and
add in text citation (made the mistake of converting an already
converted file, which caused the error). in the relationship between
firearm mortality rate within the U.S. and number of permissive /
restrictive gun laws, what can be potential confounders? what about for
a country level project? (learned that other than political climate,
potential confounders can also include demographics and economic
conditions). Check for grammar mistakes.

Code

``` r

rbibutils::bibConvert(
  "35613099.nbib", "ref1.bib",
  informat = "nbib", outformat = "bibtex"
)
```

Code

``` r

rbibutils::bibConvert(
  "13254394.nbib", "ref2.bib",
  informat = "nbib", outformat = "bibtex"
)
```

Brima, Yusuf, and Marcellin Atemkeng. 2026. “An Empirical Study of
Machine Learning Robustness and Scalability for Imbalanced Tabular
Clinical Data in Emergency and Critical Care.” *Scientific Reports*
(England) 16 (1). <https://doi.org/10.1038/s41598-026-56413-9>.

Ilic, Irena, Ivana Zivanovic Macuzic, Sanja Kocic, and Milena Ilic.
2022. “Worldwide Suicide Mortality Trends by Firearm (1990-2019): A
Joinpoint Regression Analysis.” *PloS One* (United States) 17 (5):
e0267817. <https://doi.org/10.1371/journal.pone.0267817>.
