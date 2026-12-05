# Workflow and reproducibility notes

The selected source files in [03_scripts](../03_scripts/) are unchanged copies of original analytical scripts. Their README describes the sequence, scope and non-distributed dependencies. `SHA256SUMS.txt` records their file hashes. The original project used R 4.3.2; the manuscript documents the principal estimation and validation packages.

The scripts are retained for inspection of the analytical procedures. They are not an independently tested, self-contained execution pipeline. The historical input paths, approved analytical records, proprietary mapping and original provenance checks have been preserved; some required inputs are not distributed. Scripts covering the wider multilevel research, combined reporting scripts and standalone code for certain supplementary investigations are not included. Figure generation depends on a frozen aggregate reporting input and macOS Quartz. See the script-level README for further qualifications.

The manuscript, Online Resource 1 and [Online Resource 2](../04_outputs_public/ESM_2.xlsx) document the reported model specifications, validation, sensitivity analyses and estimates. The repository supports methodological transparency and auditability rather than claiming independent end-to-end computational reproduction.
