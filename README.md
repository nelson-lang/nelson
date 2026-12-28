<div align="center">
  <a href="https://nelson-lang.github.io/nelson-website/" target="_blank">
    <img src="https://github.com/nelson-lang/nelson/blob/master/resources/banner_nelson_small.png?raw=true" alt="Nelson Logo" width="210" height="142"></img>
  </a>
  <h3>Free and open-source numerical computing, on your desktop or in your browser.</h3>
  <a href="https://nelson-lang.github.io/nelson-everywhere/" target="_blank">
    <img src="https://img.shields.io/badge/Try%20Nelson%20Everywhere-in%20your%20browser-654FF0?style=for-the-badge&logo=webassembly&logoColor=white" alt="Try Nelson Everywhere in your browser" height="42"></img>
  </a>
  <p>No installation: Nelson runs in your browser with WebAssembly.</p>
  <p>
    <a href="https://github.com/nelson-lang/nelson/actions/workflows/ccpp.yml"><img src="https://github.com/nelson-lang/nelson/workflows/C%2FC%2B%2B%20CI/badge.svg" alt="C/C++ CI"></a>
    <a href="https://github.com/nelson-lang/nelson/actions/workflows/codeql-analysis-cpp.yml"><img src="https://github.com/nelson-lang/nelson/actions/workflows/codeql-analysis-cpp.yml/badge.svg" alt="CodeQL"></a>
    <a href="https://bestpractices.coreinfrastructure.org/projects/602"><img src="https://bestpractices.coreinfrastructure.org/projects/602/badge" alt="Best Practices"></a>
  </p>
</div>

# The Nelson Language

Nelson is an open-source numerical computing language for engineering, scientific computing, and education. It provides more than 3,000 functions, native or written in Nelson, covering array computation, linear algebra, signal processing, data analysis, visualization, and external language interfaces.

Nelson follows the array-oriented conventions used by established numerical computing environments and GNU Octave, while keeping its own module system, file formats, engine interfaces, and execution model.

## **Example**

```matlab
A = [4 1; 1 3];
b = [1; 2];
x = A \ b          % solve a linear system

[X, Y, Z] = peaks();
surf(X, Y, Z);     % plot a surface
shading interp
```

![Surface plot in Nelson](https://raw.githubusercontent.com/nelson-lang/nelson-website/master/images/v2/figure_surf_peaks.png)

## **What's New in Nelson 2.0**

Nelson 2.0 is a major release:

- Bytecode engine: loops and recursive functions run much faster.
- Object-oriented programming with `classdef`.
- NFlow (1.0.0-beta.1): a block diagram editor for modeling and simulation.
- Web desktop and WebAssembly build: [Nelson in a browser](https://nelson-lang.github.io/nelson-everywhere/), with no installation.
- Debugger in the editor and `.nlx` notebooks.

![NFlow model with a scope and dashboard controls](modules/nflow_gui/help/images/nflow_tutorial_dashboard_diagram.png)

![3-D plot in the Nelson web desktop](resources/nelson_web_desktop.png)

See the [changelog](CHANGELOG.md) for the full list of changes.

## **Features**

- **Language:** bytecode engine, `classdef`, packages, `arguments` blocks, sparse and N-dimensional arrays, tables, and dates.
- **Scientific computing:** linear algebra, signal and image processing, ODE solvers, optimization, statistics, and control.
- **Visualization:** 2-D and 3-D plots, `uifigure` applications, and `.nlx` notebooks.
- **NFlow (1.0.0-beta.1):** block diagram simulation, C and Rust code generation, FMI and SSP.
- **Performance:** OpenMP, SIMD, MPI, and optional GPU computing through WebGPU.
- **Interfacing:** C, C++, Fortran (FFI and MEX), Python, Julia, REST, and a built-in MCP server for AI agents.
- **Extensibility:** the Nelson Modules Manager (`nmm`) and module templates, [with builtins](https://github.com/nelson-lang/module_skeleton) or [macros only](https://github.com/nelson-lang/module_skeleton_basic).

The [documentation](https://nelson-lang.github.io/nelson-gitbook/releases/en_US/latest/index.html) describes every function.

## **Resources**

- **Homepage:** <https://nelson-lang.github.io/nelson-website/>
- **GitBook:** <https://nelson-lang.github.io/nelson-gitbook/>
- **Documentation:** <https://nelson-lang.github.io/nelson-gitbook/releases/en_US/latest/index.html>
- **Debugger Reference:** <https://nelson-lang.github.io/nelson-gitbook/releases/en_US/latest/debugger/index.html>
- **Docker:** <https://hub.docker.com/r/nelsonsoftware/nelson/>
- **Gitter:** <https://gitter.im/nelson-lang/Lobby>
- **YouTube:** <https://www.youtube.com/channel/UCdZMnH0HC9XflNGAFFiRX9g>
- **X:** <https://x.com/Nelson_software>
- **LinkedIn:** <https://www.linkedin.com/groups/13576150>
- **DeepWiki** [![Ask DeepWiki](https://deepwiki.com/badge.svg)](https://deepwiki.com/nelson-lang/nelson)

## **Contributing**

- [Build from source](BUILDING.md)
- [Contributing guide](CONTRIBUTING.md)
- [Roadmap](ROADMAP.md)
- [Security policy](SECURITY.md)
- [How to cite Nelson](CITATION.cff)

If this project is useful to you, consider [starring it on GitHub](https://github.com/nelson-lang/nelson/stargazers). Repository stars provide a simple signal of usage and help prioritize ongoing maintenance.

## **License**

Nelson is delivered under dual-license:

- [![License (GNU Lesser General Public License (LGPL) v3.0)](<https://img.shields.io/badge/License-GNU%20Lesser%20General%20Public%20License%20(LGPL)%20v3.0-blue.svg?style=flat-square>)](https://opensource.org/licenses/LGPL-3.0)

  or

- [![License (GNU General Public License (GPL) v3.0)](<https://img.shields.io/badge/license-GNU%20General%20Public%20License%20(GPL)%20v3.0-blue.svg?style=flat-square>)](https://opensource.org/licenses/GPL-3.0)

Third-party components redistributed with Nelson are listed in [THIRDPARTY.md](THIRDPARTY.md).

## **Trademarks**

Nelson is an independent free software project, not affiliated with, endorsed by, or sponsored by any third party. See [TRADEMARKS.md](TRADEMARKS.md) for the full notice.

## **Download**

[![Get it from the Snap Store](https://snapcraft.io/static/images/badges/en/snap-store-black.svg)](https://snapcraft.io/nelson)

<a href='https://flathub.org/apps/io.github.nelson_lang.Nelson'>
<img width='240' alt='Get it on Flathub' src='https://flathub.org/api/badge?locale=en'/>
</a>

Windows, with the [Windows Package Manager](https://winstall.app/apps/NelsonNumericalSoftware.Nelson):

```powershell
winget install NelsonNumericalSoftware.Nelson
```

Linux, with Snap or Flatpak:

```bash
sudo snap install nelson
```

```bash
flatpak install flathub io.github.nelson_lang.Nelson
```

Docker:

```bash
docker pull nelsonsoftware/nelson
```

Installers for Windows and macOS, and Linux packages, are on the [releases page](https://github.com/nelson-lang/nelson/releases).

## **Supported Platforms**

Nelson is tested on the platforms listed below. **[Download](https://github.com/nelson-lang/nelson/releases)** options and **[continuous integration (CI)](https://github.com/nelson-lang/nelson/actions/workflows/ccpp.yml)** status are shown for each supported target.

| **Operating System** | **Architecture** |    **CI**    | **Binaries** |
| :------------------: | :--------------: | :----------: | :----------: |
|    Windows 10, 11    |   x86-64 (\*1), arm64   | ✓  |  installer   |
|     macOS 15, 26     |      arm64       | ✓  |     .dmg     |
|     Ubuntu 26.04     |      x86-64      | ✓  |  .deb, Snap, Flatpak  |
|     Ubuntu 26.04     |      arm64       | ✓  |  .deb, Snap, Flatpak  |
|     Ubuntu 24.04     |      x86-64      |    ✓      |     .deb, Flatpak     |
|      Fedora 45       |      x86-64      | ✓  |       Flatpak       |
|      Arch Linux      |      x86-64      | ✓  |   Flatpak          |

The Flatpak package is published on [Flathub](https://flathub.org/apps/io.github.nelson_lang.Nelson).

_Note: The continued support of some platforms may depend on community contributions._

(\*1) On Windows x64, the processor must be an Intel or AMD x86-64 CPU that supports the [AVX2](https://en.wikipedia.org/wiki/Advanced_Vector_Extensions#CPUs_with_AVX2) instruction set.

Official distribution of 32-bit Windows binary versions has been discontinued.

Allan CORNET (nelson.numerical.computation@gmail.com)
