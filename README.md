---
output:
  pdf_document: default
  html_document: default
---
# picture_preprocessing - R package to pre-process RDVs used in PICTURE

For more information or to engage with us, please email [DRESupport@gosh.nhs.uk](mailto:DRESupport@gosh.nhs.uk).

## Quickstart steps
* Test that the package is ok on your computer
  * `devtools::check()`
* Build and install the package locally for testing
  * `devtools::install()`
  * Probably skip updates, press 3


## picture_preprocessing
This library contains there aspects preprocessing csv RDVs (preprocess.R), coonverting preprocessed RDVs to parquet format (csv_to_parquet.R), and a main function that runs everything (preprocess_save_all.R).Important configuration information is stored in a config.yml file and preprocessing uses this information to identify the root folder RDV datasets are stored in, and which sets to run.


| Config key | Description |
|------------|-------------|
|`root_path`|The root path all RDV datasets are found in|
|`external_data_dir`|The location of external data sources needed to pre-process RDVs|
|`test_root_path`|The root path that test RDVs for unit testing are found|
|`folders`|The RDV datasets to be pre-processed. Default (all RDVs) is ""|
|`version`|Specify if version 1 or 2 of the DRE data extraction is being used|
|`pii_cols`|Columns removed from rdvs|
|`omop`|List of OMOP datasets to processed for each a config ymal filename is needed|


### Version

The file structure of the standard data extracts changed between version 1 and version 2. In version 1 rdv files are found in a `DataExtraction` folder.
In version 2 they are found in `data` folder. These details are stored in the version_details.yaml file.

| Config key | Description |
|------------|-------------|
|`data_dir`|Root folder in the extraction folder that the rdvs are in|
|`real_data`|Folder RDVs are foun in|
|`prepros_real_data`|Folder preprocessed CSVs will be saved to|
|`dummy_data`|Folder dummy RDVs can be found in|
|`prepros_dummy_data`|Folder preprocessed CSVs will be saved to|

### OMOP
Picture_preprocessing can extract demographics, condition, and measurement tables from OMOP databases and
prepare them for PICTURE. To do this the OMOP database details must be added to the `omop_to_parquet` and
`connect_to_omop` functions and an OMOP config yaml specified. An example one can be seen in the config folder.

| Config key | Description |
|------------|-------------|
|`name`|Name of OMOP dataset|
|`concept_ids`|List of concepts to search for in the database|
|`start_date`|Cohort start date|
|`end_date`|Cohort end date|
|`external_data_dir`|Path to external data directory|
|`output_folder`|output folder path|
|`table`|List of tables to search for. For each table a list of columns to keep is needed.|

## Run

This can be run in the local development environment. To only run pre-processing add `preprocess`, for parquet add `parquet` and to run both leave blank, e.g.:

```r
devtools::load_all(); preprocessing::run()
devtools::load_all(); preprocessing::run(method_call="preprocess")
```

Preprocessed RDVs are saved as csv files in new folders in the data folder with real data in `PreprocessedCSV` and dummy data in `DummyPreprocessedCSV`.

### Removing processed CSVs
Currently RDVs are loaded as CSV files and after preprocessing they are saved as pre-processed CSVs. By default they are kept but they can be removed during generation:

```r
devtools::load_all(); preprocessing::run(processed_csvs="remove")
```


## Development instructions

### Setup dependencies
As the package MUST include all of the dependencies in the DESCRIPTION file, we
are not using renv for this repository. To install all of the dependencies, you
just need to run the first installation of it locally and it will automatically
install all of the missing required imports.

```r
devtools::install()
```
### External Data

Datasets needed for PICTURE can be found in the [picture.platform](https://github.com/gosh-dre/picture.platform) repo

### Useful tools
```r
# Test load the package
devtools::load_all()
# Manually cause roxygen2 to run to populate `man/`
devtools::document()
# Add a new package to the DESCRIPTION file
usethis::use_package("ggplot2")
# Run testthat tests
devtools::test()
# Package validity tests (includes testthat tests)
devtools::check()
```

## Validation and Verification Testing
We are using [{testthat}](https://testthat.r-lib.org/) for automated testing of code in this package.

### Running tests
The following are useful functions to run the unit tests

* To run all tests:
  * `devtools::test()`
* To run the tests in a single open testthat file:
  * `devtools::test_active_file()`
* To automatically run tests when source files change:
  * `devtools::auto_test()`


### Core Contributors
- Jonny Sheldon (Maintainer)
- Eleni Pissaridou (Maintainer)
- Stuart Bowyer

### Email
To contact the team please use DRESupport@gosh.nhs.uk

### Acknowledgements

- DRIVE Team Great Ormond Street Hospital

## Disclaimer
DISCLAIMER – this openly published repository represents a “major version” snapshot of a project that is not actively developed on Github.  Therefore, anyone using all or part of this repository must take responsibility for ensuring the use of up-to-date secure versions of relevant packages and code interpreters when running the code.  As stated in the license, the software is provided “as is” without any kind of warranty.   For more information, please refer to the license file in the repository.

## Licenses

All code is released under the [MIT License][mit]. All documentation is [© Crown copyright][copyright] (2025) and available under the terms
of the [Open Government License 3.0][ogl].

[mit]: LICENSE
[copyright]: http://www.nationalarchives.gov.uk/information-management/re-using-public-sector-information/uk-government-licensing-framework/crown-copyright/
[ogl]: http://www.nationalarchives.gov.uk/doc/open-government-licence/version/3/
