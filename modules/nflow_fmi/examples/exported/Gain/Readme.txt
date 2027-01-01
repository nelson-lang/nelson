Gain: y = 2 * u, FMI 3.0 Co-Simulation, exported by NFlow (Nelson 2.0.1).
Tests a continuous Float64 input and output.
Input: Gain_in.csv (u = sin(t)). Reference: Gain_ref.csv, computed by NFlow
driving this FMU: y(t) = 2 * u(t - 0.01), and y(0) = 0.
Binaries: Windows, Linux and macOS, x86_64 and ARM64.
The C sources are in the FMU.
