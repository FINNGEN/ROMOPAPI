# Get connection
Sys.setenv(HADESEXTAS_TESTING_ENVIRONMENT = "AtlasDevelopment-full")
Sys.setenv(BUILD_COUNTS_TABLE = "FALSE")
source("tests/testthat/setup.R")

# List of conceptIds to extract
conceptIds <- c(
    317009, # Snomed: Asthma
    255573, # Snomed: COPD. Listed on its own so its tree gets into the person bridge
    # (it is otherwise only reached through 320136/4024567, which are excluded below).
    45596282, # ICD10: Asthma
    21601855, # ATC level 4: C10AA (Statins)
    320136, # Big graph, parent of Asthma snomed concept (Disorders of the respiratory system)
    4024567, # biger
    21600744, # bug in plot
    40652733 # LOINC Group "C reactive protein", for getMeasurementValueHistogram().
    # Has no events of its own; its two descendants (3020460 serum/plasma, 3051387
    # capillary blood) both carry values in mg/L, so one unit yields two stackable series.
)

# 320136 and 4024567 are deliberately huge (population-wide) trees: fine for the
# record-level tables, but a person-level bridge fans out to one row per person
# per stratum, so including them there blows the fixture up 10x+. Keep the
# person bridge to the narrower concepts.
personBridgeConceptIds <- setdiff(conceptIds, c(320136, 4024567))

CDMdbHandler <- HadesExtras_createCDMdbHandlerFromList(
    test_cohortTableHandlerConfig,
    loadConnectionChecksLevel = "basicChecks"
)
# uncomment to create code counts tables

# database-dependent, from databasesConfig.yml (BQfull) via setup.R
visitSourceGroupConceptIds <- test_visitSourceGroupConceptIds

createCodeCountsTables(
    CDMdbHandler,
    visitSourceGroupConceptIds = visitSourceGroupConceptIds
)
helper_createSqliteDatabaseFromDatabase(
    CDMdbHandler,
    conceptIds = conceptIds,
    personBridgeConceptIds = personBridgeConceptIds,
    pathToSqliteDatabase = "inst/testdata/data/FinnGenR13_countsOnly.sqlite"
)


# Test
connection <- DatabaseConnector::connect(DatabaseConnector::createConnectionDetails(
    dbms = "sqlite",
    server = "inst/testdata/data/FinnGenR13_countsOnly.sqlite"
))

DatabaseConnector::dbListTables(connection) |>
    sort() |>
    expect_equal(c(
        "cdm_source",
        "code_counts",
        "concept",
        "concept_ancestor",
        "observed_persons_counts_stratified",
        "stratified_code_counts",
        "stratified_measurements",
        "stratified_persons"
    ))

dplyr::tbl(connection, "concept") |>
    dplyr::count() |>
    dplyr::pull(n) |>
    expect_gt(0)

dplyr::tbl(connection, "concept_ancestor") |>
    dplyr::count() |>
    dplyr::pull(n) |>
    expect_gt(0)

dplyr::tbl(connection, "code_counts") |>
    dplyr::count() |>
    dplyr::pull(n) |>
    expect_gt(0)

dplyr::tbl(connection, "stratified_code_counts") |>
    dplyr::count() |>
    dplyr::pull(n) |>
    expect_gt(0)

dplyr::tbl(connection, "stratified_persons") |>
    dplyr::count() |>
    dplyr::pull(n) |>
    expect_gt(0)

dplyr::tbl(connection, "stratified_measurements") |>
    dplyr::count() |>
    dplyr::pull(n) |>
    expect_gt(0)

dplyr::tbl(connection, "observed_persons_counts_stratified") |>
    dplyr::count() |>
    dplyr::pull(n) |>
    expect_gt(0)

# the measurement descendants must actually carry values, or the histogram tests are vacuous
dplyr::tbl(connection, "stratified_measurements") |>
    dplyr::filter(concept_id %in% c(3020460, 3051387) | maps_to_concept_id %in% c(3020460, 3051387)) |>
    dplyr::count() |>
    dplyr::pull(n) |>
    expect_gt(0)

# how many units it was recorded in (each unit is its own histogram)
dplyr::tbl(connection, "stratified_measurements") |>
    dplyr::count(concept_id, unit_concept_id) |>
    dplyr::collect() |>
    print(n = 50)

dplyr::tbl(connection, "cdm_source") |>
    dplyr::count() |>
    dplyr::pull(n) |>
    expect_gt(0)

# visit_group_concept_id
dplyr::tbl(connection, "stratified_code_counts") |>
    dplyr::count(visit_group_concept_id) |> 
    dplyr::left_join(dplyr::tbl(connection, "concept"), by=c("visit_group_concept_id"="concept_id")) |> 
    print(n =2122)

dplyr::tbl(connection, "stratified_code_counts") |>
    dplyr::distinct(visit_group_concept_id) |> 
    dplyr::pull(visit_group_concept_id) |>
    (\(x) expect_false(all(x %in% visitSourceGroupConceptIds)))()


dplyr::tbl(connection, "stratified_code_counts") |> 
  head()
