//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
// Bridge that lets the nflow_blocks "fmu" block drive a real FMI 3.0
// Co-Simulation FMU, without nflow_blocks depending on fmi4c. Implements the
// IFmuComponent seam over FmiPackage / FmiInstance and registers the factory
// at load time. A .fmu archive is extracted with the ZIP-slip-hardened UnZip
// into a temporary directory owned (and cleaned) by the component.
//=============================================================================
#include "FmuComponent.hpp"
#include "FmiPackage.hpp"
#include "FmiInstance.hpp"
#include "Unzip.hpp"
#include "characters_encoding.hpp"
#include <algorithm>
#include <atomic>
#include <chrono>
#include <cmath>
#include <filesystem>
#include <limits>
#include <unordered_map>
#include <unordered_set>
#include <vector>
//=============================================================================
namespace Nelson {
//=============================================================================
namespace NFlow {
    //=============================================================================
    namespace {
        //=============================================================================
        std::filesystem::path
        makeOwnedStagingDir(
            const char* prefix, const std::filesystem::path& source, std::error_code& ec)
        {
            static std::atomic<unsigned long long> counter { 0 };
            const auto base = std::filesystem::temp_directory_path(ec);
            const auto tick = std::chrono::steady_clock::now().time_since_epoch().count();
            const std::string stem = source.stem().u8string();
            for (int attempt = 0; attempt < 64; ++attempt) {
                std::filesystem::path staging = base
                    / (std::string(prefix) + "_" + std::to_string(tick) + "_"
                        + std::to_string(counter.fetch_add(1)) + "_" + stem);
                ec.clear();
                if (std::filesystem::create_directory(staging, ec)) {
                    return staging;
                }
            }
            return {};
        }
        //=============================================================================
        class FmuComponentImpl : public IFmuComponent
        {
            struct Port
            {
                uint32_t vr;
                int dataType; // FmiDataType as int
                int width; // array element count (1 for scalar)
            };

        public:
            FmuComponentImpl() = default;

            ~FmuComponentImpl() override
            {
                m_instance.reset();
                m_package.reset();
                if (!m_stagingDir.empty()) {
                    std::error_code ec;
                    std::filesystem::remove_all(m_stagingDir, ec);
                }
            }

            bool
            load(const std::string& fmuPath, SimDiagnostic& diag)
            {
                std::error_code ec;
                std::filesystem::path p(std::filesystem::u8path(fmuPath));
                std::string unzippedDir;

                if (std::filesystem::is_directory(p, ec)) {
                    unzippedDir = fmuPath;
                } else if (std::filesystem::is_regular_file(p, ec)) {
                    std::filesystem::path staging = makeOwnedStagingDir("nflow_fmu", p, ec);
                    if (staging.empty()) {
                        diag.code = "fmu_extract";
                        diag.message = "Cannot create a temporary directory to extract the FMU.";
                        diag.fatal = true;
                        return false;
                    }
                    try {
                        wstringVector entries;
                        UnZip(utf8_to_wstring(fmuPath), staging.wstring(), entries);
                    } catch (...) {
                        std::filesystem::remove_all(staging, ec);
                        diag.code = "fmu_extract";
                        diag.message = "Failed to extract the FMU archive '" + fmuPath + "'.";
                        diag.fatal = true;
                        return false;
                    }
                    m_stagingDir = staging.string();
                    unzippedDir = m_stagingDir;
                } else {
                    diag.code = "fmu_not_found";
                    diag.message = "FMU path is neither a directory nor a file: '" + fmuPath + "'.";
                    diag.fatal = true;
                    return false;
                }

                std::string err;
                m_package = Fmi::FmiPackage::loadUnzipped("nflow_fmu", unzippedDir, err);
                if (!m_package) {
                    diag.code = "fmu_load";
                    diag.message
                        = err.empty() ? ("Failed to load FMU from '" + fmuPath + "'.") : err;
                    diag.fatal = true;
                    return false;
                }
                const Fmi::FmiModelInfo& mi = m_package->info();
                if (!mi.supportsCoSimulation && !mi.supportsScheduledExecution) {
                    diag.code = "fmu_no_cosim";
                    diag.message = "FMU does not support Co-Simulation.";
                    diag.fatal = true;
                    return false;
                }
                for (const Fmi::FmiVariable& v : mi.variables) {
                    if (!v.clocks.empty()) {
                        m_clocksOf[v.valueReference] = v.clocks;
                    }
                    if (v.dataType == Fmi::FmiDataType::Clock) {
                        // A periodic input clock is ticked by the host from its
                        // interval and has no port; a triggered input clock is an
                        // input port (rising edge), an output clock an output port.
                        m_hasClocks = true;
                        if (v.causality == Fmi::FmiCausality::Input) {
                            if (isPeriodic(v)) {
                                m_periodic.push_back({ v.valueReference, v.intervalVariability,
                                    v.intervalDecimal, v.shiftDecimal, kNever });
                            } else {
                                m_inputVr.push_back(
                                    { v.valueReference, static_cast<int>(v.dataType), 1 });
                            }
                        } else if (v.causality == Fmi::FmiCausality::Output) {
                            m_outputClockVrs.push_back(v.valueReference);
                            m_outputVr.push_back(
                                { v.valueReference, static_cast<int>(v.dataType), 1 });
                        }
                        continue;
                    }
                    const bool text = isTextDataType(v.dataType)
                        && (v.causality == Fmi::FmiCausality::Output
                            || v.causality == Fmi::FmiCausality::Input);
                    if (!isSupportedDataType(v.dataType) && !text) {
                        // Clock variables and text parameters cannot map onto a
                        // signal port; they are skipped. String and Binary inputs
                        // and outputs become text ports (string signals).
                        continue;
                    }
                    const int width = std::max(1, v.arraySize);
                    if (v.causality == Fmi::FmiCausality::Output) {
                        m_outputVr.push_back(
                            { v.valueReference, static_cast<int>(v.dataType), width });
                    } else if (v.causality == Fmi::FmiCausality::Input) {
                        m_inputVr.push_back(
                            { v.valueReference, static_cast<int>(v.dataType), width });
                    } else if (v.causality == Fmi::FmiCausality::Parameter) {
                        m_paramVrByName[v.name]
                            = { v.valueReference, static_cast<int>(v.dataType) };
                    } else if (v.causality == Fmi::FmiCausality::StructuralParameter) {
                        m_structVrByName[v.name]
                            = { v.valueReference, static_cast<int>(v.dataType) };
                    }
                }
                return true;
            }

            // Split the block's parameter overrides into structural parameters (set
            // in Configuration Mode; a dimension bound to one resizes its array
            // ports) and regular tunable parameters. Returns false on an FMI error.
            bool
            applyStructuralParameters(const std::vector<std::string>& parameterNames,
                const std::vector<double>& parameterValues, SimDiagnostic& diag)
            {
                std::vector<std::pair<uint32_t, uint64_t>> overridesByVr;
                std::vector<size_t> structIdx;
                for (size_t i = 0; i < parameterNames.size(); ++i) {
                    auto it = m_structVrByName.find(parameterNames[i]);
                    if (it != m_structVrByName.end()) {
                        structIdx.push_back(i);
                        overridesByVr.emplace_back(
                            it->second.first, (uint64_t)std::llround(parameterValues[i]));
                    }
                }
                if (!structIdx.empty()) {
                    std::string err;
                    if (!m_instance->enterConfigurationMode(err)) {
                        diag.code = "fmu_config";
                        diag.message = err;
                        diag.fatal = true;
                        return false;
                    }
                    for (size_t i : structIdx) {
                        auto it = m_structVrByName.find(parameterNames[i]);
                        if (!m_instance->setTyped(it->second.second, { it->second.first },
                                { parameterValues[i] }, err)) {
                            diag.code = "fmu_set_structural";
                            diag.message = err;
                            diag.fatal = true;
                            return false;
                        }
                    }
                    if (!m_instance->exitConfigurationMode(err)) {
                        diag.code = "fmu_config";
                        diag.message = err;
                        diag.fatal = true;
                        return false;
                    }
                    // Recompute the effective port widths: an array dimension bound
                    // to one of the overridden structural parameters changed size.
                    for (Port& p : m_inputVr) {
                        refreshPortWidth(p, overridesByVr);
                    }
                    for (Port& p : m_outputVr) {
                        refreshPortWidth(p, overridesByVr);
                    }
                }
                return true;
            }

            void
            refreshPortWidth(
                Port& p, const std::vector<std::pair<uint32_t, uint64_t>>& overridesByVr)
            {
                for (const Fmi::FmiVariable& v : m_package->info().variables) {
                    if (v.valueReference == p.vr) {
                        p.width = std::max(1, Fmi::effectiveArraySize(v, overridesByVr));
                        return;
                    }
                }
            }

            static bool
            isSupportedDataType(Fmi::FmiDataType t)
            {
                switch (t) {
                case Fmi::FmiDataType::Float64:
                case Fmi::FmiDataType::Float32:
                case Fmi::FmiDataType::Int8:
                case Fmi::FmiDataType::UInt8:
                case Fmi::FmiDataType::Int16:
                case Fmi::FmiDataType::UInt16:
                case Fmi::FmiDataType::Int32:
                case Fmi::FmiDataType::UInt32:
                case Fmi::FmiDataType::Int64:
                case Fmi::FmiDataType::UInt64:
                case Fmi::FmiDataType::Boolean:
                case Fmi::FmiDataType::Enumeration:
                    return true;
                default:
                    return false;
                }
            }

            bool
            initialize(double startTime, double stopTime,
                const std::vector<std::string>& parameterNames,
                const std::vector<double>& parameterValues, SimDiagnostic& diag) override
            {
                std::string err;
                const Fmi::FmiModelInfo& mi = m_package->info();
                m_startTime = startTime;
                m_useSE = m_requestSE || !mi.supportsCoSimulation;
                if (m_useSE) {
                    if (!mi.supportsScheduledExecution) {
                        diag.code = "fmu_no_scheduled_execution";
                        diag.message = "FMU does not support Scheduled Execution.";
                        diag.fatal = true;
                        return false;
                    }
                    m_instance = m_package->instantiateScheduledExecution(
                        "nflow_fmu", false, &FmuComponentImpl::onClockUpdate, this, err);
                } else {
                    // Clocks are driven in Event Mode.
                    m_instance
                        = m_package->instantiateCoSimulation("nflow_fmu", false, err, m_hasClocks);
                }
                if (!m_instance) {
                    diag.code = "fmu_instantiate";
                    diag.message = err.empty() ? "FMU instantiation failed." : err;
                    diag.fatal = true;
                    return false;
                }
                if (!applyStructuralParameters(parameterNames, parameterValues, diag)) {
                    return false;
                }
                const bool stopDefined = stopTime > startTime;
                const bool tolDefined = m_relTol > 0.0;
                if (!m_instance->enterInitializationMode(tolDefined, tolDefined ? m_relTol : 0.0,
                        startTime, stopDefined, stopTime, err)) {
                    diag.code = "fmu_init";
                    diag.message = err;
                    diag.fatal = true;
                    return false;
                }
                // Tunable parameters are applied in initialization mode, typed per variable.
                if (!parameterNames.empty()) {
                    for (size_t i = 0; i < parameterNames.size(); ++i) {
                        auto it = m_paramVrByName.find(parameterNames[i]);
                        if (it == m_paramVrByName.end()) {
                            continue;
                        }
                        if (!m_instance->setTyped(it->second.second, { it->second.first },
                                { parameterValues[i] }, err)) {
                            diag.code = "fmu_set_param";
                            diag.message = err;
                            diag.fatal = true;
                            return false;
                        }
                    }
                }
                if (m_deferInit) {
                    // Coordinated initialization: stay in initialization mode so
                    // the host can exchange connected values before the first step.
                    m_inInit = true;
                    return true;
                }
                if (!m_instance->exitInitializationMode(err)) {
                    diag.code = "fmu_init";
                    diag.message = err;
                    diag.fatal = true;
                    return false;
                }
                return afterInitialization(diag);
            }

            static bool
            isTextDataType(Fmi::FmiDataType t)
            {
                return t == Fmi::FmiDataType::String || t == Fmi::FmiDataType::Binary;
            }

            static int
            exactKindOf(int dataType)
            {
                const auto t = static_cast<Fmi::FmiDataType>(dataType);
                if (isTextDataType(t)) {
                    return 3;
                }
                return t == Fmi::FmiDataType::Int64 ? 1 : (t == Fmi::FmiDataType::UInt64 ? 2 : 0);
            }

            bool
            setInputString(
                int port, const std::vector<std::string>& values, SimDiagnostic& diag) override
            {
                if (!m_instance || port < 0 || port >= (int)m_inputVr.size()) {
                    return false;
                }
                const Port& p = m_inputVr[port];
                std::vector<std::string> vals(values);
                vals.resize(p.width);
                if (m_clocksOf.count(p.vr) != 0) {
                    // Clocked text input: written in Event Mode when its clock ticks.
                    m_clockedInText[p.vr] = { p.dataType, vals };
                    return true;
                }
                std::string err;
                if (!m_instance->setStringValues(p.dataType, { p.vr }, vals, err)) {
                    diag.code = "fmu_set_inputs";
                    diag.message = err;
                    return false;
                }
                return true;
            }

            bool
            getOutputString(int port, std::vector<std::string>& out, SimDiagnostic& diag) override
            {
                if (!m_instance || port < 0 || port >= (int)m_outputVr.size()) {
                    return false;
                }
                const Port& p = m_outputVr[port];
                if (m_clocksOf.count(p.vr) != 0) {
                    // Clocked text output: the value read when its clock last ticked.
                    auto it = m_clockedOutText.find(p.vr);
                    out = (it != m_clockedOutText.end()) ? it->second
                                                         : std::vector<std::string>(p.width);
                    return true;
                }
                std::string err;
                if (!m_instance->getStringValues(p.dataType, { p.vr }, out, err, p.width)) {
                    diag.code = "fmu_get_outputs";
                    diag.message = err;
                    return false;
                }
                return true;
            }

            int
            inputPortExactKind(int p) const override
            {
                return (p >= 0 && p < (int)m_inputVr.size()) ? exactKindOf(m_inputVr[p].dataType)
                                                             : 0;
            }

            int
            outputPortExactKind(int p) const override
            {
                return (p >= 0 && p < (int)m_outputVr.size()) ? exactKindOf(m_outputVr[p].dataType)
                                                              : 0;
            }

            bool
            setInputI64(int port, const long long* values, int n, SimDiagnostic& diag) override
            {
                if (!m_instance || port < 0 || port >= (int)m_inputVr.size()) {
                    return false;
                }
                const Port& p = m_inputVr[port];
                std::vector<long long> vals(values, values + std::min(n, p.width));
                vals.resize(p.width, 0);
                std::string err;
                if (!m_instance->setInt64Exact(p.dataType, { p.vr }, vals, err)) {
                    diag.code = "fmu_set_inputs";
                    diag.message = err;
                    return false;
                }
                return true;
            }

            bool
            getOutputI64(int port, long long* out, int n, SimDiagnostic& diag) override
            {
                if (!m_instance || port < 0 || port >= (int)m_outputVr.size()) {
                    return false;
                }
                const Port& p = m_outputVr[port];
                std::vector<long long> vals;
                std::string err;
                if (!m_instance->getInt64Exact(p.dataType, { p.vr }, vals, err, p.width)) {
                    diag.code = "fmu_get_outputs";
                    diag.message = err;
                    return false;
                }
                for (int k = 0; k < n; ++k) {
                    out[k] = (k < (int)vals.size()) ? vals[k] : 0;
                }
                return true;
            }

            bool
            getVariableByName(const std::string& name, double& value, SimDiagnostic& diag) override
            {
                if (!m_instance) {
                    return false;
                }
                for (const Fmi::FmiVariable& v : m_package->info().variables) {
                    if (v.name != name) {
                        continue;
                    }
                    if (!isSupportedDataType(v.dataType) || v.arraySize > 1) {
                        diag.code = "fmu_variable_type";
                        diag.message = "variable '" + name + "' is not a numeric scalar";
                        return false;
                    }
                    std::vector<double> vals;
                    std::string err;
                    if (!m_instance->getTyped(
                            static_cast<int>(v.dataType), { v.valueReference }, vals, err)
                        || vals.empty()) {
                        diag.code = "fmu_get_variable";
                        diag.message = err;
                        return false;
                    }
                    value = vals[0];
                    return true;
                }
                diag.code = "fmu_unknown_variable";
                diag.message = "the FMU has no variable '" + name + "'";
                return false;
            }

            bool
            setParameterByName(const std::string& name, double value, SimDiagnostic& diag) override
            {
                auto it = m_paramVrByName.find(name);
                if (!m_instance || it == m_paramVrByName.end()) {
                    diag.code = "fmu_unknown_parameter";
                    diag.message = "the FMU has no parameter '" + name + "'";
                    return false;
                }
                std::string err;
                if (!m_instance->setTyped(
                        it->second.second, { it->second.first }, { value }, err)) {
                    diag.code = "fmu_set_param";
                    diag.message = err;
                    return false;
                }
                return true;
            }

            void
            setDeferredInitialization(bool defer) override
            {
                m_deferInit = defer;
            }

            void
            setScheduledExecution(bool scheduled) override
            {
                m_requestSE = scheduled;
            }

            bool
            inInitialization() const override
            {
                return m_inInit;
            }

            bool
            finishInitialization(SimDiagnostic& diag) override
            {
                if (!m_inInit) {
                    return true;
                }
                m_inInit = false;
                std::string err;
                if (!m_instance || !m_instance->exitInitializationMode(err)) {
                    diag.code = "fmu_init";
                    diag.message = err.empty() ? "exitInitializationMode failed" : err;
                    diag.fatal = true;
                    return false;
                }
                return afterInitialization(diag);
            }

            int
            numInputs() const override
            {
                return static_cast<int>(m_inputVr.size());
            }

            int
            numOutputs() const override
            {
                return static_cast<int>(m_outputVr.size());
            }

            int
            inputPortWidth(int p) const override
            {
                return (p >= 0 && p < (int)m_inputVr.size()) ? m_inputVr[p].width : 1;
            }

            int
            outputPortWidth(int p) const override
            {
                return (p >= 0 && p < (int)m_outputVr.size()) ? m_outputVr[p].width : 1;
            }

            bool
            configurePorts(const std::vector<std::string>& inputNames,
                const std::vector<std::string>& outputNames, SimDiagnostic& diag) override
            {
                const Fmi::FmiModelInfo& mi = m_package->info();
                auto findVar = [&](const std::string& name) -> const Fmi::FmiVariable* {
                    for (const Fmi::FmiVariable& v : mi.variables) {
                        if (v.name == name) {
                            return &v;
                        }
                    }
                    return nullptr;
                };
                auto buildPorts = [&](const std::vector<std::string>& names, const char* which,
                                      std::vector<Port>& out) -> bool {
                    std::vector<Port> ports;
                    for (const std::string& name : names) {
                        const Fmi::FmiVariable* v = findVar(name);
                        if (v == nullptr) {
                            diag.code = "fmu_port_name";
                            diag.message
                                = std::string("FMU has no ") + which + " variable '" + name + "'.";
                            diag.fatal = true;
                            return false;
                        }
                        if (v->dataType == Fmi::FmiDataType::Clock
                            && v->causality == Fmi::FmiCausality::Input && isPeriodic(*v)) {
                            diag.code = "fmu_port_type";
                            diag.message = std::string("FMU ") + which + " variable '" + name
                                + "' is a periodic clock: it is ticked from its interval and "
                                  "has no port.";
                            diag.fatal = true;
                            return false;
                        }
                        if (!isSupportedDataType(v->dataType) && !isTextDataType(v->dataType)
                            && v->dataType != Fmi::FmiDataType::Clock) {
                            diag.code = "fmu_port_type";
                            diag.message = std::string("FMU ") + which + " variable '" + name
                                + "' has an unsupported type.";
                            diag.fatal = true;
                            return false;
                        }
                        ports.push_back({ v->valueReference, static_cast<int>(v->dataType),
                            std::max(1, v->arraySize) });
                    }
                    out = std::move(ports);
                    return true;
                };
                // An empty list keeps the full enumeration.
                if (!inputNames.empty() && !buildPorts(inputNames, "input", m_inputVr)) {
                    return false;
                }
                if (!outputNames.empty() && !buildPorts(outputNames, "output", m_outputVr)) {
                    return false;
                }
                return true;
            }

            bool
            setInputs(const double* values, int n, SimDiagnostic& diag) override
            {
                if (n <= 0 || m_inputVr.empty() || !m_instance) {
                    return true;
                }
                std::string err;
                int at = 0;
                for (const Port& port : m_inputVr) {
                    if (at >= n) {
                        break;
                    }
                    if (isTextDataType(static_cast<Fmi::FmiDataType>(port.dataType))) {
                        // Text ports are written through setInputString.
                        at += port.width;
                        continue;
                    }
                    if (static_cast<Fmi::FmiDataType>(port.dataType) == Fmi::FmiDataType::Clock) {
                        // Triggered input clock: ticks on a rising edge (the
                        // first sample only sets the reference level).
                        const double v = values[at];
                        auto it = m_trigLast.find(port.vr);
                        if (it != m_trigLast.end() && it->second <= 0.0 && v > 0.0
                            && std::find(
                                   m_pendingTriggered.begin(), m_pendingTriggered.end(), port.vr)
                                == m_pendingTriggered.end()) {
                            m_pendingTriggered.push_back(port.vr);
                        }
                        m_trigLast[port.vr] = v;
                        at += port.width;
                        continue;
                    }
                    const int w = std::min(port.width, n - at);
                    std::vector<double> vals(values + at, values + at + w);
                    if (m_clocksOf.count(port.vr) != 0) {
                        // Clocked input: written when one of its clocks ticks.
                        m_clockedIn[port.vr] = { port.dataType, vals };
                        at += port.width;
                        continue;
                    }
                    if (!m_instance->setTyped(port.dataType, { port.vr }, vals, err)) {
                        diag.code = "fmu_set";
                        diag.message = err;
                        return false;
                    }
                    at += port.width;
                }
                return true;
            }

            bool
            getOutputs(double* out, int n, SimDiagnostic& diag) override
            {
                if (n <= 0 || m_outputVr.empty() || !m_instance) {
                    return true;
                }
                std::string err;
                int at = 0;
                for (const Port& port : m_outputVr) {
                    if (at >= n) {
                        break;
                    }
                    if (isTextDataType(static_cast<Fmi::FmiDataType>(port.dataType))) {
                        // Text ports are read through getOutputString.
                        const int wt = std::min(port.width, n - at);
                        for (int k = 0; k < wt; ++k) {
                            out[at + k] = 0.0;
                        }
                        at += port.width;
                        continue;
                    }
                    std::vector<double> value;
                    if (static_cast<Fmi::FmiDataType>(port.dataType) == Fmi::FmiDataType::Clock) {
                        // Output clock: 1 over the communication step it ticked in.
                        value.assign(1, m_ticked.count(port.vr) != 0 ? 1.0 : 0.0);
                    } else if (m_clocksOf.count(port.vr) != 0) {
                        // Clocked output: the value read when its clock last ticked.
                        auto it = m_clockedOut.find(port.vr);
                        if (it != m_clockedOut.end()) {
                            value = it->second;
                        }
                    } else if (!m_instance->getTyped(
                                   port.dataType, { port.vr }, value, err, port.width)) {
                        diag.code = "fmu_get";
                        diag.message = err;
                        return false;
                    }
                    const int w = std::min(port.width, n - at);
                    for (int k = 0; k < w; ++k) {
                        out[at + k] = (k < (int)value.size()) ? value[k] : 0.0;
                    }
                    at += port.width;
                }
                return true;
            }

            bool
            doStep(double currentTime, double stepSize, SimDiagnostic& diag) override
            {
                if (!m_instance) {
                    return false;
                }
                if (m_hasClocks || m_useSE) {
                    m_ticked.clear();
                }
                if (m_inInit && !finishInitialization(diag)) {
                    return false;
                }
                if (m_useSE) {
                    return stepScheduled(currentTime, currentTime + stepSize, diag);
                }
                if (m_hasClocks && !m_pendingTriggered.empty()) {
                    // Triggered clocks that ticked at the start of the step.
                    std::vector<uint32_t> trig;
                    trig.swap(m_pendingTriggered);
                    if (!enterEvent(diag) || !processEvent(currentTime, trig, {}, diag)
                        || !leaveEvent(diag)) {
                        return false;
                    }
                }
                const double tEnd = currentTime + stepSize;
                double t = currentTime;
                if (m_hasClocks && m_package->info().canHandleVariableStepSize) {
                    // A periodic clock whose tick falls inside the communication
                    // step ticks at its own time: the step is split there.
                    for (int guard = 0; guard < 1000000; ++guard) {
                        double next = kNever;
                        for (const PeriodicClock& c : m_periodic) {
                            next = std::min(next, c.nextTick);
                        }
                        if (!(next > t + timeEps(t) && next < tEnd - timeEps(tEnd))) {
                            break;
                        }
                        bool stop = false;
                        bool event = false;
                        if (!advance(t, next - t, stop, event, diag)) {
                            return false;
                        }
                        if (stop) {
                            return true;
                        }
                        t = next;
                        if (!enterEvent(diag) || !processEvent(t, {}, duePeriodic(t), diag)
                            || !leaveEvent(diag)) {
                            return false;
                        }
                    }
                }
                bool stop = false;
                bool event = false;
                if (!advance(t, tEnd - t, stop, event, diag)) {
                    return false;
                }
                if (stop) {
                    return true;
                }
                if (m_hasClocks) {
                    // Periodic clocks due by the end of the step (and events the
                    // FMU asked for) are handled at the communication point.
                    std::vector<size_t> due = duePeriodic(tEnd);
                    if (!due.empty() || event) {
                        if (!enterEvent(diag) || !processEvent(tEnd, {}, due, diag)
                            || !leaveEvent(diag)) {
                            return false;
                        }
                    }
                }
                return true;
            }

            // One fmi3DoStep from t over h. `stop` is set when the FMU asks to
            // terminate (the run stops early and keeps its results), `event`
            // when it needs event handling.
            bool
            advance(double t, double h, bool& stop, bool& event, SimDiagnostic& diag)
            {
                std::string err;
                Fmi::FmiStepResult step;
                if (!m_instance->doStep(t, h, step, err)) {
                    diag.code = "fmu_step";
                    diag.message = err;
                    return false;
                }
                if (step.earlyReturn) {
                    diag.code = "fmu_early_return";
                    diag.message
                        = "FMU returned early at t=" + std::to_string(step.lastSuccessfulTime)
                        + "; fixed-step NFlow blocks cannot reschedule the communication step.";
                    return false;
                }
                if (step.terminateRequested) {
                    diag.requestStop = true;
                    diag.code = "fmu_terminate";
                    diag.message = "FMU requested termination at t=" + std::to_string(t + h);
                    stop = true;
                }
                event = step.eventEncountered;
                return true;
            }

            void
            setSolverTolerance(double relTol) override
            {
                m_relTol = relTol;
            }

            bool
            canSaveState() const override
            {
                return m_package && m_package->info().canGetAndSetState;
            }

            bool
            saveState(SimDiagnostic& diag) override
            {
                if (!m_instance) {
                    return false;
                }
                if (m_inInit && !finishInitialization(diag)) {
                    return false;
                }
                std::string err;
                if (!m_instance->saveState(err)) {
                    diag.code = "fmu_save_state";
                    diag.message = err;
                    return false;
                }
                // The host-side clock schedule is part of the state: a step
                // redone after restoreState() ticks the same clocks again.
                m_savedClocks = { m_periodic, m_pendingTriggered, m_trigLast, m_ticked, m_clockedIn,
                    m_clockedOut, m_clockedInText, m_clockedOutText };
                return true;
            }

            bool
            restoreState(SimDiagnostic& diag) override
            {
                if (!m_instance) {
                    return false;
                }
                std::string err;
                if (!m_instance->restoreState(err)) {
                    diag.code = "fmu_restore_state";
                    diag.message = err;
                    return false;
                }
                m_periodic = m_savedClocks.periodic;
                m_pendingTriggered = m_savedClocks.pendingTriggered;
                m_trigLast = m_savedClocks.trigLast;
                m_ticked = m_savedClocks.ticked;
                m_clockedIn = m_savedClocks.clockedIn;
                m_clockedOut = m_savedClocks.clockedOut;
                m_clockedInText = m_savedClocks.clockedInText;
                m_clockedOutText = m_savedClocks.clockedOutText;
                return true;
            }

        private:
            static constexpr double kNever = std::numeric_limits<double>::infinity();

            // An input clock the host ticks from its interval (periodic).
            struct PeriodicClock
            {
                uint32_t vr;
                Fmi::FmiIntervalVariability kind;
                double interval;
                double shift;
                double nextTick;
            };

            struct ClockedValue
            {
                int dataType;
                std::vector<double> values;
            };

            struct ClockedText
            {
                int dataType;
                std::vector<std::string> values;
            };

            static bool
            isPeriodic(const Fmi::FmiVariable& v)
            {
                return v.intervalVariability != Fmi::FmiIntervalVariability::Triggered
                    && v.intervalVariability != Fmi::FmiIntervalVariability::None;
            }

            static void
            onClockUpdate(void* environment)
            {
                if (environment != nullptr) {
                    static_cast<FmuComponentImpl*>(environment)->m_clockUpdated = true;
                }
            }

            static double
            timeEps(double t)
            {
                return 1e-9 * std::max(1.0, std::fabs(t));
            }

            bool
            fail(SimDiagnostic& diag, const char* code, const std::string& err)
            {
                diag.code = code;
                diag.message = err;
                return false;
            }

            bool
            enterEvent(SimDiagnostic& diag)
            {
                std::string err;
                return m_instance->enterEventMode(err) || fail(diag, "fmu_event", err);
            }

            bool
            leaveEvent(SimDiagnostic& diag)
            {
                std::string err;
                return m_instance->enterStepMode(err) || fail(diag, "fmu_event", err);
            }

            bool
            clockedBy(uint32_t vr, const std::vector<uint32_t>& ticking) const
            {
                auto it = m_clocksOf.find(vr);
                if (it == m_clocksOf.end()) {
                    return false;
                }
                for (uint32_t c : it->second) {
                    if (std::find(ticking.begin(), ticking.end(), c) != ticking.end()) {
                        return true;
                    }
                }
                return false;
            }

            // Writes the latest values of the inputs clocked by a ticking clock.
            bool
            writeClockedInputs(const std::vector<uint32_t>& ticking, SimDiagnostic& diag)
            {
                std::string err;
                for (const auto& item : m_clockedIn) {
                    if (clockedBy(item.first, ticking)
                        && !m_instance->setTyped(
                            item.second.dataType, { item.first }, item.second.values, err)) {
                        return fail(diag, "fmu_set", err);
                    }
                }
                for (const auto& item : m_clockedInText) {
                    if (clockedBy(item.first, ticking)
                        && !m_instance->setStringValues(
                            item.second.dataType, { item.first }, item.second.values, err)) {
                        return fail(diag, "fmu_set", err);
                    }
                }
                return true;
            }

            // Output clocks that ticked join `ticking`; the outputs clocked by a
            // ticking clock are read and kept until their clock ticks again.
            bool
            readClockedOutputs(
                std::vector<uint32_t>& ticking, bool queryClocks, SimDiagnostic& diag)
            {
                std::string err;
                if (queryClocks && !m_outputClockVrs.empty()) {
                    std::vector<bool> active;
                    if (!m_instance->getClocks(m_outputClockVrs, active, err)) {
                        return fail(diag, "fmu_clock", err);
                    }
                    for (size_t i = 0; i < active.size() && i < m_outputClockVrs.size(); ++i) {
                        if (active[i]) {
                            m_ticked.insert(m_outputClockVrs[i]);
                            ticking.push_back(m_outputClockVrs[i]);
                        }
                    }
                }
                for (const Port& p : m_outputVr) {
                    const auto t = static_cast<Fmi::FmiDataType>(p.dataType);
                    if (t == Fmi::FmiDataType::Clock || !clockedBy(p.vr, ticking)) {
                        continue;
                    }
                    if (isTextDataType(t)) {
                        std::vector<std::string> text;
                        if (!m_instance->getStringValues(
                                p.dataType, { p.vr }, text, err, p.width)) {
                            return fail(diag, "fmu_get", err);
                        }
                        m_clockedOutText[p.vr] = text;
                        continue;
                    }
                    std::vector<double> vals;
                    if (!m_instance->getTyped(p.dataType, { p.vr }, vals, err, p.width)) {
                        return fail(diag, "fmu_get", err);
                    }
                    m_clockedOut[p.vr] = vals;
                }
                return true;
            }

            // Next tick of a periodic clock that ticked at `time`. Intervals the
            // FMU computes are read back (a countdown clock ticks again only
            // when the FMU sets a new interval).
            void
            advancePeriodic(PeriodicClock& c, double time)
            {
                using K = Fmi::FmiIntervalVariability;
                if (c.kind == K::Constant || c.kind == K::Fixed) {
                    if (c.interval <= 0.0) {
                        c.nextTick = kNever;
                        return;
                    }
                    while (c.nextTick <= time + timeEps(time)) {
                        c.nextTick += c.interval;
                    }
                    return;
                }
                std::vector<double> iv;
                std::vector<bool> changed;
                std::string err;
                const bool ok = m_instance->getIntervalDecimal({ c.vr }, iv, changed, err)
                    && !iv.empty() && !changed.empty();
                if (ok && changed[0]) {
                    c.interval = iv[0];
                } else if (c.kind == K::Countdown) {
                    c.nextTick = kNever;
                    return;
                }
                c.nextTick = c.interval > 0.0 ? time + c.interval : kNever;
            }

            std::vector<size_t>
            duePeriodic(double tEnd) const
            {
                std::vector<size_t> due;
                for (size_t i = 0; i < m_periodic.size(); ++i) {
                    if (m_periodic[i].nextTick <= tEnd + timeEps(tEnd)) {
                        due.push_back(i);
                    }
                }
                return due;
            }

            // Co-Simulation Event Mode at `time`: the triggered input clocks and
            // the due periodic clocks tick, their clocked inputs are written,
            // output clocks and clocked outputs are read, then the discrete
            // states are updated.
            bool
            processEvent(double time, const std::vector<uint32_t>& triggered,
                const std::vector<size_t>& periodic, SimDiagnostic& diag)
            {
                std::vector<uint32_t> ticking(triggered);
                for (size_t i : periodic) {
                    ticking.push_back(m_periodic[i].vr);
                }
                std::string err;
                if (!writeClockedInputs(ticking, diag)) {
                    return false;
                }
                if (!ticking.empty()
                    && !m_instance->setClocks(
                        ticking, std::vector<bool>(ticking.size(), true), err)) {
                    return fail(diag, "fmu_clock", err);
                }
                if (!readClockedOutputs(ticking, true, diag)) {
                    return false;
                }
                bool changed = false;
                bool terminate = false;
                if (!m_instance->updateDiscreteStates(changed, terminate, err)) {
                    return fail(diag, "fmu_event", err);
                }
                for (size_t i : periodic) {
                    advancePeriodic(m_periodic[i], time);
                }
                if (terminate) {
                    diag.requestStop = true;
                    diag.code = "fmu_terminate";
                    diag.message = "FMU requested termination at t=" + std::to_string(time);
                }
                return true;
            }

            // Scheduled Execution: activates the model partition of one clock.
            bool
            activatePartition(uint32_t vr, double time, SimDiagnostic& diag)
            {
                std::vector<uint32_t> ticking { vr };
                if (!writeClockedInputs(ticking, diag)) {
                    return false;
                }
                m_clockUpdated = false;
                std::string err;
                if (!m_instance->activateModelPartition(vr, time, err)) {
                    return fail(diag, "fmu_activate", err);
                }
                const bool outputClocksTicked = m_clockUpdated;
                m_clockUpdated = false;
                return readClockedOutputs(ticking, outputClocksTicked, diag);
            }

            // Scheduled Execution over [t, tEnd]: triggered clocks at t, then
            // every periodic tick due by tEnd at its own time, in time order.
            bool
            stepScheduled(double t, double tEnd, SimDiagnostic& diag)
            {
                std::vector<uint32_t> trig;
                trig.swap(m_pendingTriggered);
                for (uint32_t vr : trig) {
                    if (!activatePartition(vr, t, diag)) {
                        return false;
                    }
                }
                for (int guard = 0; guard < 1000000; ++guard) {
                    size_t best = m_periodic.size();
                    for (size_t i = 0; i < m_periodic.size(); ++i) {
                        if (m_periodic[i].nextTick <= tEnd + timeEps(tEnd)
                            && (best == m_periodic.size()
                                || m_periodic[i].nextTick < m_periodic[best].nextTick)) {
                            best = i;
                        }
                    }
                    if (best == m_periodic.size()) {
                        break;
                    }
                    PeriodicClock& c = m_periodic[best];
                    const double tick = c.nextTick;
                    if (!activatePartition(c.vr, tick, diag)) {
                        return false;
                    }
                    advancePeriodic(c, tick);
                }
                return true;
            }

            // After Initialization Mode: the first tick of each periodic clock
            // is scheduled and the clocks due at the start time tick (in Event
            // Mode for Co-Simulation, which the FMU is in at that point).
            bool
            afterInitialization(SimDiagnostic& diag)
            {
                if (!m_hasClocks) {
                    return true;
                }
                using K = Fmi::FmiIntervalVariability;
                for (PeriodicClock& c : m_periodic) {
                    if (c.kind != K::Constant && c.kind != K::Fixed) {
                        std::vector<double> iv;
                        std::vector<bool> changed;
                        std::string err;
                        if (m_instance->getIntervalDecimal({ c.vr }, iv, changed, err)
                            && !iv.empty() && iv[0] > 0.0) {
                            c.interval = iv[0];
                        }
                    }
                    c.nextTick = c.interval > 0.0 ? m_startTime + c.shift : kNever;
                }
                if (m_useSE) {
                    return stepScheduled(m_startTime, m_startTime, diag);
                }
                std::vector<uint32_t> trig;
                trig.swap(m_pendingTriggered);
                return processEvent(m_startTime, trig, duePeriodic(m_startTime), diag)
                    && leaveEvent(diag);
            }

            struct ClockSnapshot
            {
                std::vector<PeriodicClock> periodic;
                std::vector<uint32_t> pendingTriggered;
                std::unordered_map<uint32_t, double> trigLast;
                std::unordered_set<uint32_t> ticked;
                std::unordered_map<uint32_t, ClockedValue> clockedIn;
                std::unordered_map<uint32_t, std::vector<double>> clockedOut;
                std::unordered_map<uint32_t, ClockedText> clockedInText;
                std::unordered_map<uint32_t, std::vector<std::string>> clockedOutText;
            };
            ClockSnapshot m_savedClocks;
            bool m_hasClocks = false; // the FMU declares clock variables
            bool m_requestSE = false; // the block asked for Scheduled Execution
            bool m_useSE = false; // Scheduled Execution instance
            std::atomic<bool> m_clockUpdated { false }; // set by the FMU (SE)
            double m_startTime = 0.0;
            std::vector<PeriodicClock> m_periodic;
            std::vector<uint32_t> m_outputClockVrs;
            std::vector<uint32_t> m_pendingTriggered; // triggered clocks to tick
            std::unordered_map<uint32_t, double> m_trigLast; // last trigger level
            std::unordered_set<uint32_t> m_ticked; // output clocks of the last step
            std::unordered_map<uint32_t, std::vector<uint32_t>> m_clocksOf;
            std::unordered_map<uint32_t, ClockedValue> m_clockedIn;
            std::unordered_map<uint32_t, std::vector<double>> m_clockedOut;
            // Clocked String / Binary variables: exchanged in Event Mode only.
            std::unordered_map<uint32_t, ClockedText> m_clockedInText;
            std::unordered_map<uint32_t, std::vector<std::string>> m_clockedOutText;
            double m_relTol = 0.0; // diagram relative tolerance (0 => FMU default)
            bool m_deferInit = false; // initialize() leaves initialization mode open
            bool m_inInit = false; // in initialization mode (coordinated init)
            std::string m_stagingDir;
            std::unique_ptr<Fmi::FmiPackage> m_package;
            std::unique_ptr<Fmi::FmiInstance> m_instance;
            std::vector<Port> m_inputVr;
            std::vector<Port> m_outputVr;
            // (valueReference, FmiDataType as int) per parameter (parameters stay scalar).
            std::unordered_map<std::string, std::pair<uint32_t, int>> m_paramVrByName;
            // Structural parameters (settable only in Configuration Mode; array
            // dimensions may be bound to their values).
            std::unordered_map<std::string, std::pair<uint32_t, int>> m_structVrByName;
        };
        //=============================================================================
        struct FmuFactoryRegistrar
        {
            FmuFactoryRegistrar()
            {
                registerFmuComponentFactory(
                    [](const std::string& fmuPath,
                        SimDiagnostic& diag) -> std::unique_ptr<IFmuComponent> {
                        auto comp = std::make_unique<FmuComponentImpl>();
                        if (!comp->load(fmuPath, diag)) {
                            return nullptr;
                        }
                        return comp;
                    });
            }
        };
        //=============================================================================
        static FmuFactoryRegistrar g_fmuFactoryRegistrar;
        //=============================================================================
    } // namespace
    //=============================================================================
} // namespace NFlow
//=============================================================================
} // namespace Nelson
//=============================================================================
