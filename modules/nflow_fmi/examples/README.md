# FMI examples

<img src="../../../snap/gui/logo.png" alt="Nelson" width="96">

This page is provided by the Nelson project, not by the Modelica Association or
the FMI Project. It gives the compatibility information of NFlow, the block
diagram tool of [Nelson](https://github.com/nelson-lang/nelson).

## Exporting

See [FMUs exported by NFlow](exported/README.md): example FMUs, reference results
and the tools that imported them.

## Importing

NFlow (Nelson 2.0.1) imports and simulates the FMUs of these exporting tools:

| Exporting tool | FMI | Result | Platform | Date |
| --- | --- | --- | --- | --- |
| Reference FMUs v0.0.40 | 2.0 and 3.0 Co-Simulation | FMI tests of the CI pass | Windows x86_64, Linux x86_64 | 2027-01-02 |
| Reference FMUs v0.0.40 | 3.0 Co-Simulation | FMI tests of the CI pass | macOS ARM64 | 2027-01-02 |

`StateSpace.fmu` has array variables: it runs as a block of a diagram
(`statespace_fmu.nflow`), not with `NFlow.fmi.coSimulate`.

The [`wasm`](wasm/README.md) folder contains the demos of the three FMI-LS-WASM
adder FMUs, for the browser version of NFlow.

## Reference FMUs

The FMUs in this directory are the Reference FMUs v0.0.40 (BSD-2-Clause, see
`wasm/LICENSE.Reference-FMUs.txt`) used by the NFlow FMI demos and tests:

| FMI version | Archives |
| --- | --- |
| 3.0 | `BouncingBall.fmu`, `Dahlquist.fmu`, `Feedthrough.fmu`, `Resource.fmu`, `Stair.fmu`, `StateSpace.fmu`, `VanDerPol.fmu` |
| 2.0 | `BouncingBall_fmi2.fmu`, `Dahlquist_fmi2.fmu`, `Feedthrough_fmi2.fmu`, `VanDerPol_fmi2.fmu` |

They keep their upstream C sources and native binaries byte for byte.
