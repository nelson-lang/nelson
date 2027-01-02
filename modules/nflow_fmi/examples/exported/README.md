# FMUs exported by NFlow

FMI 3.0 Co-Simulation FMUs exported by NFlow (Nelson >= 2.0.1), with reference
results.

| FMU | Content |
| --- | --- |
| `Gain` | Gain of 2 with one input and one output |
| `Oscillator` | Harmonic oscillator with two outputs |

## Importing tools

| Tool | Result | Platform | Date |
| --- | --- | --- | --- |
| FMPy 0.3.32 | Validates and simulates both FMUs, matches the references | Windows x86_64, Linux x86_64 | 2027-01-02 |
| fmusim 0.18.0 | Validates and simulates both FMUs, matches the references | Windows x86_64, Linux x86_64 | 2027-01-02 |
| NFlow (Nelson 2.0.1) | Imports and simulates both FMUs | Windows x86_64, Linux x86_64, macOS ARM64 | 2027-01-02 |

## Platforms

The FMUs contain the C sources and binaries for Windows, Linux and macOS.
