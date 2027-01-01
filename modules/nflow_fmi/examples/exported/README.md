# FMUs exported by NFlow

FMI 3.0 Co-Simulation FMUs exported by NFlow (Nelson >= 2.0.1), with reference
results.

| FMU | Content |
| --- | --- |
| `Gain` | Gain of 2 with one input and one output |
| `Oscillator` | Harmonic oscillator with two outputs |

## Importing tools

| Tool | Result |
| --- | --- |
| FMPy 0.3.32 | Validates and simulates both FMUs, matches the references |
| NFlow (Nelson 2.0.1) | Imports and simulates both FMUs |

## Platforms

The FMUs contain the C sources and binaries for Windows, Linux and macOS.
