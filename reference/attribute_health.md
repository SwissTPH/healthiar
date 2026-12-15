# Attribute health impacts to an environmental stressor

This function calculates the attributable health impacts (mortality or
morbidity) due to exposure to an environmental stressor (air pollution
or noise), using either relative risk (**RR**) or absolute risk
(**AR**).

Arguments for both **RR & AR** pathways

- `approach_risk`

- `exp_central`, `exp_lower`, `exp_upper`

- `cutoff_central`, `cutoff_lower`, `cutoff_upper`

- `erf_eq_central`, `erf_eq_lower`, `erf_eq_upper`

Arguments only for **RR** pathways

- `rr_central`, `rr_lower`, `rr_upper`

- `rr_increment`

- `erf_shape`

- `bhd_central`, `bhd_lower`, `bhd_upper`

- `prop_pop_exp`

Argument for **AR** pathways

- `pop_exp`

**Optional** arguments for both **RR & AR** pathways

- `geo_id_micro`, `geo_id_macro`,

- `age_group`, `sex`, `info`, `population`

- `threshold`

- `dw_central`, `dw_lower`, `dw_upper`

- `duration_central`, `duration_lower`, `duration_upper`

## Usage

``` r
attribute_health(
  approach_risk = "relative_risk",
  exp_central,
  exp_lower = NULL,
  exp_upper = NULL,
  cutoff_central = 0,
  cutoff_lower = NULL,
  cutoff_upper = NULL,
  threshold = NULL,
  pop_exp = NULL,
  erf_eq_central = NULL,
  erf_eq_lower = NULL,
  erf_eq_upper = NULL,
  rr_central = NULL,
  rr_lower = NULL,
  rr_upper = NULL,
  rr_increment = NULL,
  erf_shape = NULL,
  bhd_central = NULL,
  bhd_lower = NULL,
  bhd_upper = NULL,
  prop_pop_exp = 1,
  geo_id_micro = NULL,
  geo_id_macro = NULL,
  age_group = NULL,
  sex = NULL,
  dw_central = NULL,
  dw_lower = NULL,
  dw_upper = NULL,
  duration_central = NULL,
  duration_lower = NULL,
  duration_upper = NULL,
  info = NULL,
  main_results_by = NULL,
  population = NULL
)
```

## Arguments

- approach_risk:

  `String value` specifying the **risk method**. Options:
  `"relative_risk"` (default) or `"absolute_risk"`.

- exp_central, exp_lower, exp_upper:

  `Numeric value` or `numeric vector` specifying the **exposure
  level(s)** to the environmental stressor and (optionally) the
  corresponding lower and upper bound of the 95% confidence interval.
  See Details for more info.

- cutoff_central, cutoff_lower, cutoff_upper:

  `Numeric value` specifying the **exposure cut-off value**, i.e. the
  exposure level below which no health impacts are quantified, and
  (optionally) the corresponding lower and upper 95% confidence interval
  bounds. Default: 0, or same value as `threshold`, if it is entered. If
  `cutoff` is higher than `threshold`, the exposure-response function is
  truncated at the cut-off value. Expressed in the same unit as the
  exposure. See the vignette chapter *Cut-off vs. threshold*.

- threshold:

  `Numeric value` specifying the **effect threshold**, i.e. the exposure
  level from which the exposure-response function starts to show an
  effect. It is the anchor of the curve and is therefore subtracted from
  the exposure. Default: same value as the cut-off. Expressed in the
  same unit as the exposure. See the vignette chapter *Cut-off vs.
  threshold*.

- pop_exp:

  `Numeric vector` specifying the absolute size of the **population(s)
  exposed** to each exposure category. See Details for more info. *Only
  applicable in AR pathways; always required.*

- erf_eq_central, erf_eq_lower, erf_eq_upper:

  `String` or `function` specifying the **exposure-response function**
  and (optionally) the corresponding lower and upper 95% confidence
  interval functions. See Details for more info. *Required in AR
  pathways; in RR pathways required only if `rr_...` argument(s) not
  specified.*

- rr_central, rr_lower, rr_upper:

  `Numeric value` specifying the **central relative risk** estimate and
  (optionally) the corresponding lower and upper 95% confidence interval
  bounds. *Only applicable in RR pathways; not required if `erf_eq_...`
  argument(s) already specified.*

- rr_increment:

  `Numeric value` specifying the **exposure increment** for which the
  provided relative risk is valid. See Details for more info. *Only
  applicable in RR pathways; not required if `erf_eq_...` argument(s)
  already specified.*

- erf_shape:

  `String value` specifying the **exposure-response function shape** to
  be assumed. Options (no default): `"linear"`, `log_linear`",
  `"linear_log"`, `"log_log"`. Input exposure values must be expressed
  in same unit as the increment of the relative risk. The re-scale of
  the relative risk is unbounded above and users are responsible for the
  plausible range. *Only applicable in RR pathways; not required if
  `erf_eq_...` argument(s) already specified.*

- bhd_central, bhd_lower, bhd_upper:

  `Numeric value` or `numeric vector` providing the **baseline health
  data** of the health outcome of interest in the study population and
  (optionally) the corresponding lower bound and the upper 95%
  confidence interval bounds. See Details for more info. *Only
  applicable in RR pathways; always required.*

- prop_pop_exp:

  `Numeric value` or `numeric vector` specifying the **population
  fraction(s) exposed** for each exposure (category), i.e. the
  proportion of the **total** population that falls in each exposure
  category. Default: 1. The fractions do not have to add up to 1: the
  part of the population that they do not cover is treated as unexposed,
  i.e. it gets the relative risk of the reference level. E.g, in air
  pollution assessments everybody is usually exposed and the fractions
  add up to 1, whereas in noise assessments they typically add up to
  less than 1, because exposure is only reported above a given level.
  Accordingly, `bhd_...` must always refer to the total population. See
  Details for more info. *Only applicable in RR pathways.*

- geo_id_micro, geo_id_macro:

  `Numeric vector` or `string vector` providing **unique IDs of the
  geographic area** considered in the assessment (`geo_id_micro`) and
  (optionally) providing higher-level IDs (`geo_id_macro`) to aggregate
  the geographic areas at. See Details for more info. *Only applicable
  in assessments with multiple geographic units.*

- age_group:

  `Numeric vector` or `string vector` providing the **age groups**
  considered in the assessment. In case of use in
  `attribute_lifetable)()`, it must be a `numeric` and contain single
  year age groups. See Details for more info. *Optional argument for
  `attribute_health()`; needed for
  [`attribute_lifetable()`](https://swisstph.github.io/healthiar/reference/attribute_lifetable.md).*

- sex:

  `Numeric vector` or `string vector` specifying the **sex** of the
  groups considered in the assessment.*Optional argument.*

- dw_central, dw_lower, dw_upper:

  `Numeric value` or `numeric vector` providing the **disability
  weight** associated with the morbidity health outcome of interest and
  (optionally) the corresponding lower bound and the upper 95%
  confidence interval bounds. *Only applicable in assessments of YLD
  (years lived with disability).*

- duration_central, duration_lower, duration_upper:

  `Numeric value` or `numeric vector` providing the **duration**
  associated with the morbidity health outcome of interest in years and
  (optionally) the corresponding lower and upper bounds of the 95%
  confidence interval. Required if `dw_central` is entered. See Details
  for more info. *Only applicable in assessments of YLD (years lived
  with disability).*

- info:

  `String`, `data frame` or `tibble` providing **information about the
  assessment**. This will be added to the results table as column(s)
  keeping the name(s) that you entered with the prefix `info_` (e.g. a
  column `education` becomes `info_education`) if a `data frame` is
  entered, or as one single column called `info` if a vector is entered.
  Different values define **sub-groups** (e.g. education levels or
  exposure-outcome pairs), which are assessed separately and summed in
  the main results unless named in `main_results_by`. Values that only
  differ by age or sex (e.g. age bands) do not define additional
  sub-groups. *Optional argument.*

- main_results_by:

  `Character vector` naming the **dimensions that the main results are
  reported by**, i.e. the dimensions whose impacts must never be added
  together, e.g. different exposure-outcome pairs. By default all
  dimensions except the geographic units and the uncertainty (`_ci`)
  columns are summed in the main results. Names entered here are kept as
  separate rows instead. Options: the columns of `info` (named as you
  named them, or `"info"` if you entered a vector instead of a data
  frame), `"sex"`, `"age_group"`, `"exp_category"`, `"geo_id_micro"`,
  `"geo_id_macro"` and, in
  [`attribute_lifetable()`](https://swisstph.github.io/healthiar/reference/attribute_lifetable.md),
  `"year"`. Note that this argument does not create the `results_by_...`
  tables of the detailed output, which are available anyway: it
  determines which dimensions survive in `health_main` and in all of
  them. See the vignette chapter *Multiple exposure-outcome pairs*.
  *Optional argument.*

- population:

  `Numeric vector` **`For attribute_lifetable()`**, it is an *obligatory
  argument* specifying the **mid-year populations** per age (i.e. age
  group size = 1 year) for the (first) year of analysis.
  **`For attribute_health()`** it is an *optional argument* which
  specifies the **population used to calculate attributable impacts
  rate** per 100 000 population. See Details for more info.

## Value

This function returns a `list` containing:

1\) `health_main` (`tibble`) containing the main results;

- `impact` (`numeric` column) attributable health burden/impact

- `pop_fraction` (`numeric` column) population attributable fraction;
  only applicable in relative risk assessments

- And many more

2\) `health_detailed` (`list`) containing detailed (and interim)
results.

- `input_args` (`list`) containing all the argument inputs used in the
  background

- `input_table` (`tibble`) containing the inputs after preparation

- `results_raw` (`tibble`) containing results for all combinations of
  input (geo units, uncertainty, age and sex specific data...)

- `results_by_...` (`tibble`) containing results stratified by each
  geographic unit, age or sex.

- `results_all_ci` (`tibble`) containing the results summed as in
  `health_main` but with all combinations of central, lower and upper
  estimates (`health_main` keeps only the central estimates, apart from
  the exposure-response function)

Collapsed columns: if a row of the results merges several values of a
column (e.g. the exposure categories of an exposure distribution or the
age groups summed in `health_main`), the column is `NA` in that row and
its values are pasted as text in a new column `<column name>_collapsed`,
e.g. `exp = NA` and `exp_collapsed = "8, 9, 10"`. Here `NA` means
"several values" and not "missing value". In this way each column keeps
its type and the results of different assessments can be combined (e.g.
with
[`dplyr::bind_rows()`](https://dplyr.tidyverse.org/reference/bind_rows.html)).

## Details

**What you put in is what you get out**

The health metric you put in (e.g. absolute disease cases, deaths per
100 000 population, DALYs, prevalence, incidence, ...) is the one you
get out.

*Exception*: if you enter a disability weight (via the `dw_...`
arguments) the attributable impact will be in YLD.

**Function arguments**

`..._lower`, `..._upper` Enter `NA` for the rows without confidence
interval. Their lower and upper impacts are `NA`, and so are the sums
that include them.

`exp_central`, `exp_lower`, `exp_upper` In case of exposure bands enter
only one exposure value per band (e.g. the means of the lower and upper
bounds of the exposure bands).

`pop_exp` *Only applicable in AR pathways; always required.* In AR
pathways the population exposed per exposure category is multiplied with
the corresonding category-specific risk to obtain the absolute number of
people affected by the health outcome.

`erf_eq_central`, `erf_eq_lower`, `erf_eq_upper` *Required in AR
pathways; in RR pathways required only if rr\_... arguments not
specified.* Enter the exposure-response function as a `function`, e.g.
output from
[`stats::splinefun()`](https://rdrr.io/r/stats/splinefun.html) or
[`stats::approxfun()`](https://rdrr.io/r/stats/approxfun.html), or as a
`string` formula, e.g. `"3+c+c^2"` (with the *c* representing the
concentration/exposure). If you have x-axis (exposure) and y-axis
(relative risk) value pairs of multiple points lying on the the
exposure-response function, you could use e.g.
`stats::splinefun(x, y, method="natural")` to derive the
exposure-response function (in this example using a cubic spline natural
interpolation). `rr_increment` *Only applicable in RR pathways.*
Relative risks from the literature are valid for a specific increment in
the exposure, in case of air pollution often 10 or 5 \\\mu g/m^3\\).

`bhd_central`, `bhd_lower`, `bhd_upper` *Only applicable in RR
pathways.* Baseline health data for each exposure category must be
entered.

`prop_pop_exp` *Only applicable in RR pathways.* In RR pathways
indicates the fraction(s) (value(s) from 0 until and including 1) of the
total population exposed to the exposure categories. See equation of the
population attributable fraction for categorical exposure below.

`geo_id_macro`, `geo_id_micro` *Only applicable in assessments with
multiple geographic units.* For example, if you provide the names of the
municipalities under analysis to `geo_id_micro`, you might provide to
`geo_id_macro` the corresponding region / canton / province names.
Consequently, the vectors fed to `geo_id_micro` and `geo_id_macro` must
be of the same length.

`age_group` Can be either `numeric` or `character`. If it is numeric, it
refers to the first age of the age group. E.g. `c(0, 40, 80)` means age
groups `[0, 40), [40, 80), >=80]`.

`main_results_by` *Optional argument.* By default the impacts of all
subgroups are added up in the main results. That is meaningful for
subgroups such as education level, but not for subgroups that quantify
overlapping people in different ways, e.g. different exposure-outcome
pairs (e.g. PM2.5 and mortality vs. NO2 and asthma) or the same pair
with different relative risks for sensitivity analysis. Adding those up
would count the same people twice. Enter their names here to keep them
as separate rows. See the vignette chapter *Multiple exposure-outcome
pairs*.

`population` *Optional argument.* The population entered here is used to
determine impact rate per 100 000 population. Note the requirement for
the vector length in the paragraph *Assessment of multiple geographic
units* below.

`duration_central`, `duration_lower`, `duration_upper` *Only applicable
in assessments of YLD (years lived with disability).* Measured in years.
A value of 1 (year) refers to the prevalence-based approach, while
values above 1 to the incidence-based approach.

**Methodology**

This function can quantify the attributable health impacts by means of a
relative risk or an absolute risk (depending on the health outcome).

- Relative risk: The comparative risk assessment approach (Murray et
  al. 2003) is applied by obtaining the population attributable fraction
  (percent of cases that are attributable to the exposure) based on the
  relative risk (WHO 2003) .

- Absolute risk: The attributable cases are directly derived from
  population exposed (WHO 2011) .

Detailed information about the methodology (including equations) is
available in the package vignette. More specifically, see chapters:

- [Relative
  risk](https://swisstph.github.io/healthiar/articles/intro_to_healthiar.html#relative-risk)

- [Absolute
  risk](https://swisstph.github.io/healthiar/articles/intro_to_healthiar.html#absolute-risk)

- [Cut-off vs.
  threshold](https://swisstph.github.io/healthiar/articles/intro_to_healthiar.html#cutoff-vs-threshold)

## References

Murray CJ, Ezzati M, Lopez AD, Rodgers A, Hoorn SV (2003). “Comparative
risk assessment: conceptual framework and design.” *Epidemiology*,
**14**(4), 447-458.
[doi:10.1186/1478-7954-1-1](https://doi.org/10.1186/1478-7954-1-1) .  
  
WHO (2003). “Introduction and methods: Assessing the environmental
burden of disease at national and local levels.” World Health
Organization. <https://www.who.int/publications/i/item/9241546204>.  
  
WHO (2011). “Burden of disease from environmental noise: Quantification
of healthy life years lost in Europe.” World Health Organization.
<https://www.who.int/publications/i/item/burden-of-disease-from-environmental-noise-quantification-of-healthy-life-years-lost-in-europe>.

## See also

- Upstream:
  [`prepare_exposure`](https://swisstph.github.io/healthiar/reference/prepare_exposure.md)
  (only if no exposure data available)

- Alternative:
  [`attribute_lifetable`](https://swisstph.github.io/healthiar/reference/attribute_lifetable.md),
  [`get_paf`](https://swisstph.github.io/healthiar/reference/get_paf.md),
  [`get_risk`](https://swisstph.github.io/healthiar/reference/get_risk.md)

- Downstream:
  [`attribute_mod`](https://swisstph.github.io/healthiar/reference/attribute_mod.md),
  [`compare`](https://swisstph.github.io/healthiar/reference/compare.md),
  [`daly`](https://swisstph.github.io/healthiar/reference/daly.md),
  [`multiexpose`](https://swisstph.github.io/healthiar/reference/multiexpose.md),
  [`standardize`](https://swisstph.github.io/healthiar/reference/standardize.md),
  [`monetize`](https://swisstph.github.io/healthiar/reference/monetize.md),
  [`socialize`](https://swisstph.github.io/healthiar/reference/socialize.md)

## Author

Alberto Castro & Axel Luyten

## Examples

``` r
# Goal: attribute COPD cases to population-weighted PM2.5 exposure
# using relative risk

results <- attribute_health(
  erf_shape = "log_linear",
  rr_central = 1.369,            # Central relative risk estimate
  rr_increment = 10,             # per \mu g / m^3 increase in PM2.5 exposure
  exp_central = 8.85,            # Central exposure estimate in \mu g / m^3
  cutoff_central = 5,            # \mu g / m^3
  bhd_central = 30747            # Baseline health data: COPD incidence
 )

results$health_main$impact_rounded # Attributable cases
#> [1] 3502


# Goal: attribute cases of high annoyance to (road traffic) noise exposure
# using absolute risk

results <- attribute_health(
  approach_risk = "absolute_risk",
  exp_central = c(57.5, 62.5, 67.5, 72.5, 77.5),
  pop_exp = c(387500, 286000, 191800, 72200, 7700),
  erf_eq_central = "78.9270-3.1162*c+0.0342*c^2"
)

results$health_main$impact_rounded # Attributable high annoyance cases
#> [1] 174232


# Goal: attribute disease cases to PM2.5 exposure in multiple geographic
# units, such as municipalities, provinces, countries, ...

results <- attribute_health(
  geo_id_micro = c("Zurich", "Basel", "Geneva", "Ticino"),
  geo_id_macro = c("Ger","Ger","Fra","Ita"),
  rr_central = 1.369,
  rr_increment = 10,
  cutoff_central = 5,
  erf_shape = "log_linear",
  exp_central = c(11, 11, 10, 8),
  bhd_central = c(4000, 2500, 3000, 1500)
)

# Attributable cases (aggregated)
results$health_main$impact_rounded
#> [1] 1116  436  135

# Attributable cases (disaggregated)
results$health_detailed$results_raw |> dplyr::select(
  geo_id_micro,
  geo_id_macro,
  impact_rounded
)
#> # A tibble: 4 × 3
#>   geo_id_micro geo_id_macro impact_rounded
#>   <chr>        <chr>                 <dbl>
#> 1 Zurich       Ger                     687
#> 2 Basel        Ger                     429
#> 3 Geneva       Fra                     436
#> 4 Ticino       Ita                     135


# Goal: determine attributable YLD (years lived with disability)
results  <- attribute_health(
  exp_central = 8.85,
  prop_pop_exp = 1,
  cutoff_central = 5,
  bhd_central = 1000,
  rr_central = 1.1,
  rr_increment = 10,
  erf_shape = "log_linear",
  duration_central = 100,
  dw_central = 1,
  info = "pm2.5_yld"
)

results$health_main$impact
#> [1] 3602.934

```
