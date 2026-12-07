# IOTCvalidate
IOTC reporting-form validatator, this is the alpha release with only form 3DA implemented. 

# IOTCvalidate

`IOTCvalidate` validates statistical reporting forms submitted to the
Indian Ocean Tuna Commission (IOTC).

> **Development status:** Alpha. The package is currently being tested and
> its interface may change.

## Supported forms

The current release supports:

| Form | Versions |
|------|----------|
| 3DA  | 1.0.0, 1.1.0 |

Validation includes:

- workbook and form-version checks;
- metadata validation;
- fixed data-field validation;
- dynamic catch-header and catch-value validation;
- duplicate rows and duplicate catch columns;
- contextual checks involving dates, positions, fishing activity,
  buoys and catches.

Findings are classified as errors, warnings or notes.

## Installation

Install the development version from GitHub:

```r
# install.packages("pak")
pak::pak("iotc-secretariat/IOTCvalidate")
```
# Basic USE

```r
library(IOTCvalidate)

result <- validate_form_3DA(
  file = "path/to/Form-3DA.xlsx",
  version = "current",
  plot = FALSE
)
```

The returned object contains:

```r
result$valid
result$summary
result$findings
```

A form is valid when no findings classified as ERROR are present.
Warnings and notes remain available for review.
 
# HTML validation report
For submissions with many findings, create a summary report with a
separate detailed findings page:

```r
validation_report_split(
  result,
  output_file = "validation_report.html",
  detail_file = "validation_report_findings.html"
)
```

The reports are local HTML files and do not require an internet connection.

# Form versions
By default, the validator expects the current supported form version:
```r 
validate_form_3DA("Form-3DA.xlsx", version = "current")
```

Older supported forms can be selected explicitly:
```r
validate_form_3DA("Form-3DA.xlsx", version = "1.0.0")
```

# Documentation
A worked introduction is available with:
```r
vignette("validating-form-3da", package = "IOTCvalidate")
```
#
Feedback
This package is under active development. Please report validation problems,
unexpected results or suggestions through the GitHub issue tracker.

When reporting a problem, do not upload confidential submission data to a
public issue.

Licence
MIT © Indian Ocean Tuna Commission










