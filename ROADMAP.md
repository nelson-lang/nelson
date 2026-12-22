# Roadmap

This roadmap may change over time. It lists the main work planned
for the next major release and future releases.

Please open an issue in this repository if you have a question,
a concern, or a suggestion.

## Table of Contents

- [Nelson 3.0.0](#nelson-300)
  - [Core Language](#core-language)
  - [Performance](#performance)
  - [Code Generation and Embedded Computing](#code-generation-and-embedded-computing)
  - [User Interface](#user-interface)
  - [Graphics and Plotting](#graphics-and-plotting)
  - [NFlow Simulation Engine](#nflow-simulation-engine)
  - [GPU Computing](#gpu-computing)
  - [AI and Machine Learning](#ai-and-machine-learning)
  - [Toolboxes and Extensions](#toolboxes-and-extensions)
  - [Developer Workflow and CI/CD](#developer-workflow-and-cicd)
  - [Packaging and Distribution](#packaging-and-distribution)
- [How Can You Contribute?](#how-can-you-contribute)
- [Contributing to the Roadmap](#contributing-to-the-roadmap)
- [Previous Roadmap](#previous-roadmap)

## Nelson 3.0.0

### Core Language

- Fix bugs and continue regular maintenance
- Refactor the code to improve maintainability
- Add more compatible functions
- Add namespace aliases to simplify migration
- Gradually migrate selected C++ components to Rust to improve
  memory safety and maintainability
- Improve interoperability between C++ and Rust components
- Add a Language Server Protocol (LSP) server for IDEs such as
  VS Code, JetBrains, and Neovim

### Performance

- Improve execution speed
- Use NPU and GPU arrays to speed up numerical computations
- Add advanced sparse solvers and preconditioners
- Compile frequently used functions ahead of time (AOT)
  into native code

### Code Generation and Embedded Computing

- Generate standalone C and Rust code from Nelson functions
  and scripts
- Support Rust `no_std` for bare-metal and embedded systems
- Support static typing and fixed-size arrays
- Infer data types and array dimensions at compile time
- Generate deterministic code without dynamic memory allocation
- Support code generation for a wide range of built-in
  numerical functions
- Optimize generated code for execution speed and memory usage
- Support cross-compilation for embedded targets
- Validate generated code against Nelson execution results
- Provide tools for testing and benchmarking generated code

### User Interface

- Replace the Qt desktop interface with a full webview-based
  interface
- Support real-time collaborative editing of notebooks and
  NFlow models in the web interface

### Graphics and Plotting

- Add a full LaTeX interpreter for figure text (Done 2.1.0)
- Continue improving graphics compatibility (Done 2.1.0)
- Build interactive web dashboards from Nelson figures

### NFlow Simulation Engine

#### Interoperability

- Import and support external simulation models
- Improve compatibility with external modeling tools

#### Modeling Capabilities

- Support acausal modeling across subsystem boundaries
- Extend the block library and improve compatibility
- Link requirements to model blocks, test cases, and
  generated code

#### Simulation and Solvers

- Improve simulation performance
- Improve code generation for C and Rust
- Add differentiable simulation through the NFlow solver loop
- Add Software-in-the-Loop (SIL) test frameworks for
  generated code

### GPU Computing

- Extend `gpu_engine` (WebGPU/Dawn) with sparse GPU arrays,
  level-2 kernel fusion through lazy evaluation, and `pagefun`
  on the GPU (Done in 2.0.0)
- Improve performance on discrete GPUs
- Use GPUs to speed up Monte Carlo simulations and parameter
  sweeps for NFlow models

### AI and Machine Learning

- Import and run ONNX models
- Add Physics-Informed Neural Networks (PINNs) as NFlow blocks
- Add a simulation assistant that can read JSON-based NFlow
  models, explain model behavior, suggest parameter values,
  generate test vectors, and help diagnose simulation failures
- Expand statistics and machine learning features

### Toolboxes and Extensions

- Add advanced signal processing features, including wavelets,
  adaptive filters, and multirate signal processing
- Provide a VS Code extension with LSP support
- Add a Jupyter kernel to run Nelson in Jupyter notebooks

### Developer Workflow and CI/CD

- Make environments reproducible with lockfile-based dependency
  management for packages and toolboxes
- Run NFlow simulations and regression tests from the command
  line (Done 2.0.0)

### Packaging and Distribution

- Continue improving packages for Windows, macOS, and Linux

## How Can You Contribute?

The goals above show where the project needs help.

If you want to contribute, comment on a related issue first
to avoid duplicated work. If someone is already working on
the issue, contact them on GitHub and offer your help.

## Contributing to the Roadmap

This roadmap is open to community contributions.

You can propose new features or changes to help the project
focus on the most useful work.

## Previous Roadmap

See [Roadmap v2.0.0](ROADMAP-2.0.0.md).
