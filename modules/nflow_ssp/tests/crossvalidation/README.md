# SSP cross-validation with OMSimulator and FMPy

`test_ssp_crossvalidation.m` checks that the SSP packages written by
`NFlow.ssp.export` are read, validated and simulated by two other SSP tools,
and that their trajectories match the NFlow ones. It is skipped unless the
Python of the tools is named:

| Variable | Value |
|---|---|
| `NFLOW_XVAL_PYTHON` | A Python with `fmpy`, `numpy`, `lxml`, `requests` and `OMSimulator`. OMSimulator and the FMU binaries it loads need the Python of their platform: x86_64 on Windows (an x86_64 Python runs under emulation on Windows on ARM). |
| `NFLOW_XVAL_OMSIMULATOR` | Optional: the root of an OMSimulator 3 build (`bin/`, `lib/OMSimulator`), for instance the nightly archive of build.openmodelica.org, when that Python has no `OMSimulator` package. |

`pip install fmpy==0.3.32 OMSimulator==3.0.0.post241 numpy lxml requests`
gives both tools: when installed, the OMSimulator package downloads the
binaries of its platform (Windows x86_64, Linux x86_64, macOS). The
continuous integration runs the test with these versions on Windows x64,
Ubuntu x64 and macOS ARM64 (`.github/workflows/fmi_validation.yml`); macOS uses
OMSimulator 3.0.0.post198, as no macOS binary is published for post241.

On macOS ARM64 the FMI 2.0 cases (`ReferenceFmus2`, `SignalConditioning2`) are
left out: their Reference FMUs have no binary for that platform.

## Cases

`nflow_xval_export.m` imports each case, simulates it and exports it as an
SSP 2.0 and an SSP 1.0 package:

| Case | Content |
|---|---|
| ReferenceFmus | VanDerPol, BouncingBall, Dahlquist (Reference FMUs, FMI 3.0), parameters bound from an SSV |
| ReferenceFmus2 | The same with the FMI 2.0 Reference FMUs |
| SignalConditioning | BouncingBall into Feedthrough (FMI 3.0): unit conversion m to mm, linear transformation |
| SignalConditioning2 | The same with FMI 2.0 FMUs |
| GainChain | Two FMUs exported by NFlow (FMI 3.0) |

## Scripts

- `xval_fmpy.py <root>`: FMPy validates and reads every package, and simulates
  the FMI 2.0 ones (`fmpy_report.json`, `*_fmpy.csv`).
- `xval_fmi3.py <package> <stopTime> <stepSize>`: the FMI 3.0
  SignalConditioning, which neither tool simulates as a system. FMPy runs each
  FMU through its FMI 3.0 API under the master of the script, which reads the
  SSD of the package and exchanges the values after each communication step,
  with the unit conversions and the linear transformations of the connections
  (`<package>_fmi3.csv`).
- `xval_compare.py <root>`: compares the NFlow trajectories with the
  OMSimulator (`oms/*.csv`) and FMPy results (`compare.json`).

## What the tools do differently

The comparison takes these into account and says so in `xval_compare.py`:

- FMPy validates against the SSP 1.0 schemas only, so it rejects any 2.0
  file. Its SSP master simulates FMI 1.0 and 2.0 co-simulation only, and
  applies neither the unit conversions nor the linear transformations of the
  connections. Its connectors start at 0, with no exchange of the initial
  values. For FMI 3.0, it loads the binary of the machine and not of the
  Python process (they differ for an x86_64 Python on Windows on ARM):
  `xval_fmi3.py` sets the platform of the process.
- OMSimulator passes a value between connectors of different units without
  conversion. It loads every variable of an FMU, and has no FMI 3.0 `Binary`
  type, so the FMI 3.0 SignalConditioning case does not simulate. It runs a
  feedthrough chain within the communication step: it is compared with NFlow
  run with iterative coupling (`iterativeCoupling`).
- NFlow exchanges the values of co-simulation FMUs after the step by default,
  like FMPy; iterative coupling gives the results of OMSimulator.

## Results (7 December 2026, OMSimulator 3.0.0.post241, FMPy 0.3.32)

- Every package conforms to the OMSimulator schemas; FMPy validates and reads
  every SSP 1.0 package.
- Trajectories: the relative gap is at most 2.5e-12 over the 12 comparisons
  (OMSimulator on 4 cases in SSP 1.0 and 2.0, FMPy on 2 cases, and the FMI 3.0
  SignalConditioning in SSP 1.0 and 2.0 under the master of `xval_fmi3.py`).
