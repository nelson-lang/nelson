# SSP test corpus

Third-party SSP files used by the `nflow_ssp` tests to check reading,
validation and lossless rewriting. Each folder keeps the license of its
project. The files are unchanged copies; FMU binaries are not included,
except inside `fmu_manipulation_toolbox/bouncing.ssp`.

| Folder | Project | License | Files |
| --- | --- | --- | --- |
| `ecos/` | ecos (NTNU Aalesund) | MIT | `data/ssp/1.0/dp_ship`, `data/ssp/1.0/quarter_truck` |
| `fmu_manipulation_toolbox/` | FMU Manipulation Toolbox (Renault SAS) | BSD 2-Clause | `tests/data/containers/ssp/bouncing.ssp` |
| `libcosim/` | libcosim (Open Simulation Platform) | MPL 2.0 | `tests/data/ssp/demo`, `tests/data/ssp/linear_transformation` |
| `pyssp_standard/` | pyssp_standard | MIT | `pytest/doc/embrace` |
| `reference_fmus/` | Reference FMUs v0.0.42 (Modelica Association Project "FMI") | BSD 2-Clause | `<Model>_out.csv` of `extra/org.fmi-standard.fmi-ls-ref/` in the FMI 3.0 archives of `BouncingBall`, `Stair` and `VanDerPol`, kept for t <= 3 s |
| `ssp4sim/` | ssp4sim (Linköping University) | MIT | `resources/embrace/embrace_scen`, `tests/resources/references` |

The `reference_fmus/` files are the reference results that the upstream tool
computed for the Reference FMUs; the FMUs themselves are the ones bundled in
`nflow_fmi/examples`. Rows after t = 3 s are removed, the other rows are
unchanged.

The SSP 2.0 fixtures in `../data/` were written for these tests.
