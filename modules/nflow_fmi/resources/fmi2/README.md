# FMI 2.0 headers (shipped)

These are the official FMI 2.0 C headers (`fmi2TypesPlatform.h`,
`fmi2FunctionTypes.h`, `fmi2Functions.h`), copied verbatim from the vendored
fmi4c third-party sources (`modules/nflow_fmi/src/fmi4c/3rdparty/fmi/`).

They are shipped here, like the FMI 3.0 headers of `resources/fmi3/`, because
`NFlow.fmi.build` compiles the sources of an FMI 2.0 FMU into a platform binary and
needs these headers at run time.

Each header carries its own copyright and the 2-Clause BSD license of the
Modelica Association Project "FMI". Keep this copy in sync with the vendored
fmi4c headers after any fmi4c upgrade.
