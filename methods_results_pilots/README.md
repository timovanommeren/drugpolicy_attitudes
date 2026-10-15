# methods_results_pilots

Everything needed to build the seven-document pilot report.

    BUILD_INSTRUCTIONS.md   how to build it; read this first
    R/00_common.R           the shared helpers the seven scripts source
    R/slider_coverage.R     builds the block models from the raw export
    R/item_validity.R       sources the above and writes data/screening_cache.rds
    data/codebook.csv       item wording, ASCII
    01_data_and_items/      one folder per section: the script that produced that
    ...                     section's figures and tables, and its output
    07_item_screening/

The third input is the specification, published as an artifact on claude.ai:
"Attitudes to drug policy: specification of the pilot report". It names and
describes every figure and table.

## Naming

    fig_<section>_<n>_<slug>.png     Figure <section>.<n> in the report
    tab_<section>_<n>_<slug>.csv     Table  <section>.<n>

## Running a prototype

From this folder:

    Rscript 01_data_and_items/01_data_and_items.R

Set PROTO_ROOT to run from elsewhere. Section 07 draws 200 permutations of each
of two kinds and takes about two minutes; the rest are seconds.

Every script reads data/screening_cache.rds, which is not committed because it is
40 MB. Rebuild it by running R/item_validity.R from inside R/ (it sources
slider_coverage.R by relative path), then move the .rds into data/.

Those two scripts are the provenance of every number in this folder, kept so the
cache can be rebuilt. They are prototype-era code: the report itself should
compute from the repository's data layer rather than inherit them.

## Scope

Five displays draw less than the report must. They are marked in the scripts:

    grep -rn "PROTOTYPE SCOPE" .

BUILD_INSTRUCTIONS.md says which are shortcuts to undo and which are stated
choices to keep.
