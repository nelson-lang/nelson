# FMI examples

The FMUs in this directory are the Reference FMUs v0.0.40 (BSD-2-Clause, see
`wasm/LICENSE.Reference-FMUs.txt`) used by the NFlow FMI demos and tests:

| FMI version | Archives |
| --- | --- |
| 3.0 | `BouncingBall.fmu`, `Dahlquist.fmu`, `Feedthrough.fmu`, `Resource.fmu`, `Stair.fmu`, `StateSpace.fmu`, `VanDerPol.fmu` |
| 2.0 | `BouncingBall_fmi2.fmu`, `Dahlquist_fmi2.fmu`, `Feedthrough_fmi2.fmu`, `VanDerPol_fmi2.fmu` |

They keep their upstream native binaries and C sources byte for byte. Five FMI
3.0 archives also contain a WebAssembly component for the browser version; see
`wasm/README.md`.

## Windows ARM64

The upstream archives have no Windows ARM64 library. Each archive above also
contains a `binaries/aarch64-windows/<modelIdentifier>.dll`, compiled with MSVC
from the C sources it embeds and appended without modifying the other entries.

FMI 2.0 reserves `win64` for x86-64 Windows. Since FMI 2.0.4, other platforms use
the FMI 3.0 platform tuples, so FMI 2.0 archives use the same `aarch64-windows`
folder; on ARM64 hosts the FMI 2.0 loader tries that folder first.

`tools/add_aarch64_windows_binaries.py` adds these libraries. From the
repository root, on Windows with the MSVC ARM64 build tools:

```sh
python modules/nflow_fmi/examples/tools/add_aarch64_windows_binaries.py --manifest modules/nflow_fmi/examples/wasm/reference-fmus-build-manifest.json modules/nflow_fmi/examples/*.fmu
```

The script builds with `/Brepro`, so the archives are reproducible. It checks the
ARM64 machine type and the FMI exports, skips archives that already have the
library and refreshes the archive checksums of `wasm/reference-fmus-build-manifest.json`.
