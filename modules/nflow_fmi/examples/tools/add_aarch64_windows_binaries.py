#!/usr/bin/env python3
# ==============================================================================
# Copyright (c) 2016-present Allan CORNET (Nelson)
# ==============================================================================
# This file is part of Nelson.
# =============================================================================
# LICENCE_BLOCK_BEGIN
# SPDX-License-Identifier: LGPL-3.0-or-later
# LICENCE_BLOCK_END
# ==============================================================================
# Adds a binaries/aarch64-windows/<modelIdentifier>.dll to FMI 2.0 and FMI 3.0
# archives that embed their C sources, such as the Reference FMUs bundled in
# modules/nflow_fmi/examples.
#
# FMI 3.0: the sources and preprocessor definitions are read from
# sources/buildDescription.xml.
# FMI 2.0: the sources are the <SourceFiles> of modelDescription.xml. FMI 2.0
# reserves win64 for x86-64 Windows; since FMI 2.0.4 other platforms use the
# FMI 3.0 platform tuples, hence the same aarch64-windows folder.
#
# The DLL is compiled from the sources stored in the archive with the MSVC ARM64
# toolchain (native on Windows ARM64, cross compiler on Windows x64), then appended
# to the archive. Existing entries are kept byte for byte; an archive that already
# has an aarch64-windows binary is left untouched.
#
# Usage: add_aarch64_windows_binaries.py [--manifest <json>] <archive.fmu> ...
# --manifest updates the "sha256" of the matching "files" entries of a build
# manifest (paths relative to the manifest, as in reference-fmus-build-manifest.json).
# ==============================================================================
import argparse
import hashlib
import json
import os
import platform
import shutil
import struct
import subprocess
import sys
import tempfile
import xml.etree.ElementTree as ET
import zipfile
from pathlib import Path

PLATFORM_FOLDER = "binaries/aarch64-windows/"
IMAGE_FILE_MACHINE_ARM64 = 0xAA64
NFLOW_FMI = Path(__file__).resolve().parents[2]
# per FMI major version: headers, existing x64 folder used as entry template,
# exports checked in the built library
FMI_VERSIONS = {
    "2": {
        "headers": NFLOW_FMI / "src" / "fmi4c" / "3rdparty" / "fmi",
        "reference_folder": "binaries/win64/",
        "exports": ("fmi2GetVersion", "fmi2Instantiate", "fmi2FreeInstance"),
    },
    "3": {
        "headers": NFLOW_FMI / "resources" / "fmi3",
        "reference_folder": "binaries/x86_64-windows/",
        "exports": ("fmi3GetVersion", "fmi3InstantiateCoSimulation", "fmi3FreeInstance"),
    },
}


def find_vcvars():
    vswhere = Path(os.environ.get("ProgramFiles(x86)", r"C:\Program Files (x86)")) / \
        "Microsoft Visual Studio" / "Installer" / "vswhere.exe"
    if not vswhere.is_file():
        sys.exit("vswhere.exe not found: Visual Studio with the ARM64 C++ tools is required.")
    root = subprocess.run([str(vswhere), "-latest", "-products", "*", "-property", "installationPath"],
                          capture_output=True, text=True, check=True).stdout.strip()
    native = platform.machine().upper() == "ARM64"
    name = "vcvarsarm64.bat" if native else "vcvarsamd64_arm64.bat"
    vcvars = Path(root) / "VC" / "Auxiliary" / "Build" / name
    if not vcvars.is_file():
        sys.exit(f"{vcvars} not found: install the MSVC ARM64 build tools.")
    return vcvars


def read_build_description(archive):
    description = ET.fromstring(archive.read("modelDescription.xml"))
    version = description.get("fmiVersion", "").split(".")[0]
    if version not in FMI_VERSIONS:
        raise ValueError("not an FMI 2.0 or FMI 3.0 archive")
    # the importer loads the library named after the interfaces' modelIdentifier,
    # which may differ from the one of the build configuration (StateSpace.fmu)
    interfaces = [element for element in
                  (description.find(kind) for kind in ("CoSimulation", "ModelExchange"))
                  if element is not None]
    identifiers = {element.get("modelIdentifier") for element in interfaces}
    if len(identifiers) != 1:
        raise ValueError("expected a single modelIdentifier in modelDescription.xml")
    identifier = identifiers.pop()
    files, defines = [], []
    if version == "3":
        build = ET.fromstring(archive.read("sources/buildDescription.xml"))
        configuration = build.find("BuildConfiguration")
        for file_set in configuration.findall("SourceFileSet"):
            files += [source.get("name") for source in file_set.findall("SourceFile")]
            for definition in file_set.findall("PreprocessorDefinition"):
                value = definition.get("value")
                defines.append(definition.get("name") + ("" if value is None else "=" + value))
    else:
        for element in interfaces:
            for source in element.findall("SourceFiles/File"):
                if source.get("name") not in files:
                    files.append(source.get("name"))
    if not identifier or not files:
        raise ValueError("no source files to build")
    return dict(FMI_VERSIONS[version], identifier=identifier, files=files, defines=defines)


def pe_machine(path):
    data = path.read_bytes()
    offset = struct.unpack_from("<I", data, 0x3C)[0]
    if data[offset:offset + 4] != b"PE\0\0":
        raise ValueError(f"{path} is not a PE image")
    return struct.unpack_from("<H", data, offset + 4)[0]


def build_library(archive, build, vcvars, work):
    sources = work / "sources"
    for name in archive.namelist():
        if name.startswith("sources/") and not name.endswith("/"):
            target = work / name
            target.parent.mkdir(parents=True, exist_ok=True)
            target.write_bytes(archive.read(name))
    library = work / f"{build['identifier']}.dll"
    compile_command = " ".join(
        ["cl", "/nologo", "/O2", "/MT", "/LD", "/Brepro", "/DDISABLE_PREFIX"]
        + [f"/D{define}" for define in build["defines"]]
        + [f'/I"{sources}"', f'/I"{build["headers"]}"']
        + [f'"{sources / name}"' for name in build["files"]]
        + [f'/Fe:"{library}"', f'/Fo"{work}\\\\"', "/link", "/MACHINE:ARM64", "/Brepro"])
    exports = work / "exports.txt"
    script = work / "build.bat"
    script.write_text("@echo off\r\n"
                      f'call "{vcvars}" >nul 2>&1\r\n'
                      f"{compile_command}\r\n"
                      "if errorlevel 1 exit /b 1\r\n"
                      f'dumpbin /nologo /exports "{library}" > "{exports}"\r\n')
    result = subprocess.run(["cmd", "/d", "/c", str(script)], capture_output=True, text=True)
    if result.returncode != 0 or not library.is_file():
        raise RuntimeError(f"compilation failed:\n{result.stdout}{result.stderr}")
    if pe_machine(library) != IMAGE_FILE_MACHINE_ARM64:
        raise RuntimeError(f"{library.name} is not an ARM64 image")
    exported = exports.read_text(errors="replace").split()
    missing = [name for name in build["exports"] if name not in exported]
    if missing:
        raise RuntimeError(f"{library.name} does not export {', '.join(missing)}")
    return library.read_bytes()


def entry_like(reference, name):
    # same date, host system and permissions as the existing x64 Windows entry
    info = zipfile.ZipInfo(name, date_time=reference.date_time)
    info.create_system = reference.create_system
    info.external_attr = reference.external_attr
    info.compress_type = zipfile.ZIP_DEFLATED
    return info


def add_binary(path, vcvars):
    with zipfile.ZipFile(path) as archive:
        build = read_build_description(archive)
        names = archive.namelist()
        target = PLATFORM_FOLDER + build["identifier"] + ".dll"
        if target in names:
            print(f"{path.name}: {target} already present")
            return False
        reference_folder = build["reference_folder"]
        reference = archive.getinfo(reference_folder + build["identifier"] + ".dll")
        reference_folder = archive.getinfo(reference_folder) if reference_folder in names else None
        work = Path(tempfile.mkdtemp(prefix="fmu_aarch64_"))
        try:
            library = build_library(archive, build, vcvars, work)
        finally:
            shutil.rmtree(work, ignore_errors=True)
    with zipfile.ZipFile(path, "a") as archive:
        if reference_folder is not None and PLATFORM_FOLDER not in names:
            archive.writestr(entry_like(reference_folder, PLATFORM_FOLDER), b"")
        archive.writestr(entry_like(reference, target), library, compresslevel=9)
    print(f"{path.name}: added {target} ({len(library)} bytes)")
    return True


def update_manifest(manifest, archives):
    data = json.loads(manifest.read_text(encoding="utf-8"))
    resolved = {path.resolve(): path for path in archives}
    changed = False
    for entry in data.get("files", []):
        archive = (manifest.parent / entry["file"]).resolve()
        if archive in resolved:
            digest = hashlib.sha256(archive.read_bytes()).hexdigest()
            if entry.get("sha256") != digest:
                entry["sha256"] = digest
                changed = True
    if changed:
        newline = "\r\n" if b"\r\n" in manifest.read_bytes() else "\n"
        text = json.dumps(data, indent=2, ensure_ascii=False) + "\n"
        manifest.write_bytes(text.replace("\n", newline).encode("utf-8"))
        print(f"{manifest.name}: checksums updated")


def main():
    parser = argparse.ArgumentParser(
        description="Add aarch64-windows binaries to FMI 2.0 and FMI 3.0 archives.")
    parser.add_argument("--manifest", type=Path, help="build manifest whose checksums are updated")
    parser.add_argument("archives", nargs="+", type=Path)
    arguments = parser.parse_args()
    vcvars = find_vcvars()
    failures = 0
    for path in arguments.archives:
        try:
            add_binary(path, vcvars)
        except Exception as error:
            failures += 1
            print(f"{path.name}: {error}", file=sys.stderr)
    if arguments.manifest:
        update_manifest(arguments.manifest, arguments.archives)
    return 1 if failures else 0


if __name__ == "__main__":
    sys.exit(main())
