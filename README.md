# IOTCvalidate

## Overview

IOTCvalidate is an R package developed by the Indian Ocean Tuna Commission (IOTC) Secretariat to facilitate the validation of data submitted by Contracting Parties and Cooperating Non-Contracting Parties (CPCs).

The package provides a standardised, reproducible and accessible approach to assessing the structure, completeness, consistency and validity of IOTC data submissions prior to their integration into the IOTC databases.

## Objectives

- Provide a consistent validation framework across IOTC reporting forms.
- Identify errors, inconsistencies and potential data quality issues.
- Facilitate the correction of submissions prior to their transmission to the IOTC Secretariat.
- Reduce the administrative and technical burden associated with data validation.
- Ensure that validation rules are transparent, reproducible and maintainable.

## Installation

The development version can be installed directly from GitHub:

```r
pak::pak("iotc-secretariat/IOTCvalidate")
```

## Usage

The package is designed to minimise the technical knowledge required to validate an IOTC data submission and be as transparent as possible.

For example, to validate a completed Form 3DA workbook:

```r
library(IOTCvalidate)

validate_3da("Form-3DA.xlsx")
```

Reference data, code lists and form-specific validation rules are managed internally by the package.

Users are not required to define validation rules, prepare reference tables or modify the structure of the original submission.

## Supported reporting forms

| Form | Description | Status |
|---|---|---|
| 3DA | Activities on drifting floating objects | Under development |

Additional reporting forms will be incorporated progressively.

## Validation framework

IOTCvalidate builds upon the `form.validation` ecosystem, using a model-based approach to define the structure and validation requirements of individual IOTC reporting forms.

Validation includes:

- Structural and format checks.
- Mandatory field checks.
- Data type and permissible value checks.
- Validation against IOTC reference code lists.
- Cross-field consistency checks.
- Temporal and spatial consistency checks.
- Form-specific contextual validation rules.

Form-specific adapters translate the original reporting workbooks into the internal data model whilst retaining references to the original workbook cells.

This approach separates the definition of reporting requirements from the implementation of validation procedures and allows individual reporting forms to be maintained independently.

## Development status

IOTCvalidate is currently under active development.

The initial implementation focuses on Form 3DA. Functionality, validation rules and reporting outputs may change during development.

## Contributions

Bug reports, suggestions and contributions are welcome through the GitHub issue tracker.

## Licence

MIT
