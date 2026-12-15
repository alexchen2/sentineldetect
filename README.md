
# sentineldetect

Given a numeric dataset or numeric vector/column of data, this package identifies evidence of possible missing/de-identified values not explicitly coded as NAs ("sentinel values"), then returns them in a ranked list to the end user along with reasoning for flagging them.

## Package Overview & Rationale
Although common encodings like "999", "-1", and "N/A" exist, the encoding value that is ultimately chosen for any dataset is highly dependent on the individual collecting the data. Due to a lack of strict conventions for representing missingness or de-identification, these can ultimately take on any form (i.e. "-777", "300", etc.).

Instead of only checking for possible encodings against a hardcoded list of common options, `sentineldetect` identifies suspicious values likely to be sentinel values, through an internal scoring metric weighing multiple characteristics of the data. Values are categorized by score in order of weak to moderate to high evidence, and candidates over a certain score threshold are summarized to the user along with reasoning. The score threshold and weight of each scoring metric can be customized by the end user.

Two functions are included with this package: `detect_missing()` and `plot_missing()`. The former takes in a numeric vector and optional custom parameters, then returns a detailed summary of flagged values and contributing metrics towards the flag. The latter takes the input of `detect_missing()` and generates a bar chart, plotting each flagged value to their respective scores.

## Scoring Metrics & Thresholds

The following metrics are used in flagging suspicious values in the given data:

- **"Known sentinel code"**: Whether the value matches commonly-seen sentinel value encodings (-1, -9, -99, -999, 999, 9999).
- **"Suspicious numeric patterns"**: Whether the value consists of digits repeated three or more times (i.e. -333, 777).
- **"Outside valid range"**: If the user provides a custom range of numeric values they expect the data to fall under (through optional params `lower` and `upper`), any values outside these specified bounds are flagged (i.e. an value of 500 for a numeric vector storing ages from 18 to 90).
- **"MAD distance"**: Using a distance metric based on median absolute deviation (MAD), flags values unusually far from the data distribution's sample median.
- **"Large adjacent gap"**: Identifies values that have a clear separation from the rest of the distribution. It checks the numerical distance between adjacent observations, and flags any values that exceed an adjacent gap of `5 * median(gaps)`. 
- **"Repeated extreme value"**: Flags values that not only pass as true from the 'large adjacent gap' metric, but that also appear an abnormal amount of times in the distribution.
- **"Common central value"**: values that are positioned within the distribution are less likely to be encodings for missing values, and thus have their score reduced (by default).

The table below displays the default weights that are associated with each metric:

| Evidence | Score |
|---|---:|
| Known sentinel code | +4 |
| Suspicious numeric pattern | +2 |
| Outside valid range | +4 |
| MAD outlier | +2 |
| Large adjacent gap | +2 |
| Repeated extreme value | +2 |
| Common central value | -2 |

Users can customize these weights by passing a custom list object of numeric values to `detect_missing` (formatted as below), under the parameter `scoring_weights`. The below example shows defaults for weights:

```r
list(
  known_code = 4,
  suspicious_pattern = 2,
  outside_range = 4,
  mad_extreme = 2,
  large_gap = 2,
  repeated_extreme = 2,
  common_central = -2
)
```

Also note that the default reporting threshold is `4` (for moderate to high suspicious scores); this can be changed by the end user through the optional parameter `min_score` passed through `detect_missing`. Thresholds for each category are low/no evidence (score $\geq 1$), moderate (score $\geq 4$), and high (score $\geq 7$), given score $\in [0, \inf)$; this can also be modified by passing a list through the optional parameter `scoring_thresholds` for custom thresholds. Format this list like `list(low=1, moderate=4, high=7)`.

## Installation

Clone the repository and run the following from the project directory:

```r
devtools::install()
library(sentineldetect)
```

## Example

```r
set.seed(42)

age <- sample(18:80, 100, replace = TRUE)

age[1:4] <- 999
age[5:7] <- -1
age[8:9] <- 777
age[10] <- NA_real_
age[25] <- 17

result <- detect_missing(
  age,
  lower = 18,
  upper = 80,
  known_codes = c(-1, 999)
)

result
plot_missing(result)
```

Console output:
```
  value frequency known_code outside_range mad_distance suspicious_pattern iqr_outlier large_gap repeated_extreme mad_extreme common_central
1   999         4       TRUE          TRUE    42.762714               TRUE        TRUE      TRUE             TRUE        TRUE          FALSE
2    -1         3       TRUE          TRUE     2.203336              FALSE       FALSE      TRUE             TRUE       FALSE          FALSE
3   777         2      FALSE          TRUE    32.780251               TRUE        TRUE      TRUE             TRUE        TRUE          FALSE
4    17         1      FALSE          TRUE     1.393948              FALSE       FALSE     FALSE            FALSE       FALSE          FALSE
  score classification
1    16           High
2    12           High
3    12           High
4     4       Moderate
                                                                                                                                reasons
1 Known missing code; Suspicious numeric pattern; Outside valid range; Extreme MAD distance; Large adjacent gap; Repeated extreme value
2                                                   Known missing code; Outside valid range; Large adjacent gap; Repeated extreme value
3                     Suspicious numeric pattern; Outside valid range; Extreme MAD distance; Large adjacent gap; Repeated extreme value
4                                                                                                                   Outside valid range
```

Generated bar plot:

![Detection results](img/example_plot.png)

The `detect_missing` function also works without passing in any parameters, other than the vector of numerical values itself:

```r
detect_missing(age)
```

Refer to the man page documentation for more detailed examples.

## Limitations

The package only flags values that show a high amount of evidence of sharing characteristics with sentinel values; however, values flagged are not 100% confirmed to represent missing values. Moreover, it is currently only designed for data structures containing numerical values; categorical values through characters and strings are not supported as of now.

Also note that skewed distributions, legitimate outliers and overlapping values may affect detection performance. In particular, MAD works best on symmetric distributions, and may be less effective on heavily-skewed distributions. Future updates to the package are to address this limitation by adding additional robust outlier detection metrics.

## Contributors
- Alex Chen ([GitHub profile](https://github.com/alexchen2))
- Mohammad Sadegh Nikkar ([GitHub profile](https://github.com/nnikkar))

## References

1. [https://crispinagar.github.io/blogs/mad-anomaly-detection.html](https://crispinagar.github.io/blogs/mad-anomaly-detection.html)
2. [https://wis.kuleuven.be/stat/robust/papers/publications-1993/rousseeuwcroux-alternativestomedianad-jasa-1993.pdf](https://wis.kuleuven.be/stat/robust/papers/publications-1993/rousseeuwcroux-alternativestomedianad-jasa-1993.pdf) 
