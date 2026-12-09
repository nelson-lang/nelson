//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#define _CRT_SECURE_NO_WARNINGS
#define _USE_MATH_DEFINES
#include "SimEngine.hpp"
#include "SimEngineTypes.hpp"
#include "SimEngineBusTypes.hpp"
#include "SimEngineCoupling.hpp" // iterative co-simulation coupling (opt-in)
#include "SimEngineStrings.hpp" // string signal table
#include "SimEngineStructural.hpp" // variant subsystems and model references
#include "SimEngineResult.hpp" // result-JSON assembly helpers
#include "SimEngineFixedStep.hpp" // legacy fixed-step macro loop
#include "SimEngineSolverLoop.hpp" // RHS-based (CVODES / fixed-RK) solver loop
#include "SimEngineSchedule.hpp" // per-phase block schedules + algebraic ordering
#include "SimEngineMultirate.hpp" // base-step refinement + multi-rate table
#include "SimEngineRuntime.hpp" // progress pacing + solver/coupling config
#include "NFlowSolverNames.hpp" // the single solver-name table
#include "NFlowSolverConfig.hpp" // solver configuration fields
#include "SimEngineTopology.hpp" // model topology (blocks, layout, wiring)
#include "SimEngineInit.hpp" // INIT phase + conditional-subsystem validation
#include "SimEngineLabels.hpp" // goto/from label source resolution
#include "SimEngineAlgebraic.hpp" // algebraic-loop solve
#include "SimEngineFunctionCall.hpp" // function-call subsystem wiring
#include "SimEngineEvents.hpp" // queued UI parameter events
#include "SimEngineAssets.hpp" // packaged example roots for nflow-example:/ assets
#include "DashboardBindingManager.hpp"
#include "BlockRegistry.hpp"
#include "SolverBackend.hpp"
#include "StateLayout.hpp"
#include "FieldNames.hpp"
#include <iostream>
#include <nlohmann/json.hpp>
#include <cmath>
#include <algorithm>
#include <vector>
#include <string>
#include <map>
#include <unordered_map>
#include <functional>
#include <limits>
#include <mutex>
#include <cstdio>
#include <stdexcept>
#include <thread>
#include <chrono>
#include "SimEventBridge.hpp"
#include <filesystem>
#include <cstdlib>
//=============================================================================
#ifndef M_PI
#define M_PI 3.14159265358979323846
#endif
#ifndef M_E
#define M_E 2.71828182845904523536
#endif
//=============================================================================
using json = nlohmann::json;
//=============================================================================
namespace Nelson {
//=============================================================================
namespace NFlow {
    //=============================================================================
    static std::once_flag s_builtinsOnce;
    void
    ensureBuiltinsRegistered()
    {
        std::call_once(s_builtinsOnce, []() { registerAllBuiltinHandlers(); });
    }
    //=============================================================================
    std::string
    runSimulation(const std::string& diagramJson, int chunkSize,
        const SimProgressCallback& onProgress, const std::function<bool()>& isCancelled,
        const std::function<bool()>& isPaused)
    {
        // String signals: interned texts live for the whole run (result
        // assembly included).
        StringTableScope stringScope;
        json diagram;
        try {
            diagram = json::parse(diagramJson);
        } catch (const std::exception& ex) {
            return std::string("{\"status\":\"error\",\"reason\":\"JSON parse error: ") + ex.what()
                + "\",\"scopes\":[]}";
        }

        // A de facto standard solver name runs its NFlow solver: normalize it once,
        // here, so every later reader sees the canonical name. A substituted
        // method is reported in the result ('warnings'), never silently.
        json runWarnings = json::array();
        if (diagram.contains("solver") && diagram["solver"].is_string()) {
            const SolverNameInfo solverInfo
                = resolveSolverName(diagram["solver"].get<std::string>());
            if (solverInfo.known) {
                if (solverInfo.substituted) {
                    runWarnings.push_back({ { "code", "solverSubstituted" },
                        { "message", solverSubstitutionMessage(solverInfo) } });
                }
                diagram["solver"] = solverInfo.canonical;
            }
        }

        // Variant subsystems take their active choice and model references the
        // referenced model, both as plain subsystems; commented blocks are
        // removed ("on") or bypassed ("through"), at every level of the result.
        {
            const std::string structuralError = resolveDiagramStructure(diagram);
            if (!structuralError.empty()) {
                json err = { { "status", "error" }, { "reason", structuralError },
                    { "scopes", json::array() } };
                return err.dump();
            }
        }

        // Builtins must be registered before the signal layout: dimension rules live in
        // the block metadata.
        ensureBuiltinsRegistered();
        auto& reg = BlockRegistry::instance();

        ModelTopology topo;
        if (auto early = buildModelTopology(diagram, topo)) {
            return *early;
        }
        std::vector<Block>& blocks = topo.blocks;
        std::unordered_map<std::string, BlockId>& nameToId = topo.nameToId;
        std::unordered_map<std::string, double>& variables = topo.variables;
        BusRegistry& busRegistry = topo.busRegistry;
        // Not const: refined below for non-integer sample times.
        double dt = topo.dt;
        int samples = topo.samples;
        std::unordered_map<std::string, std::string>& labelSinks = topo.labelSinks;
        SignalLayout& sigLayout = topo.sigLayout;
        std::vector<int>& outputBase = topo.outputBase;
        std::vector<std::vector<int>>& inputIds = topo.inputIds;
        const int totalSlots = topo.totalSlots;
        PhaseSchedule sched;
        if (auto early = buildPhaseSchedule(blocks, reg, inputIds, outputBase, sched)) {
            return *early;
        }
        std::vector<int>& initIdx = sched.initIdx;
        std::vector<int>& outputIdx = sched.outputIdx;
        std::vector<int>& algIdx = sched.algIdx;
        std::vector<int>& afterStepIdx = sched.afterStepIdx;
        std::vector<int>& updateIdx = sched.updateIdx;
        std::vector<int>& algOrdered = sched.algOrdered;
        std::vector<AlgebraicComponent>& algComponents = sched.algComponents;
        const bool hasLabelBlocks = sched.hasLabelBlocks;
        const bool needsAlgebraicSolve = sched.needsAlgebraicSolve;

        // Non-integer sample times: refine the base step to the GCD so every generic
        // SampleTime becomes an integer sub-rate.
        refineBaseStepForSampleTimes(blocks, dt, samples);

        std::vector<BlockState> blockState(blocks.size());
        // One slot past the layout: a block with no output port uses outputBase ==
        // totalSlots as its "nowhere" marker, and the phases write through it. Without
        // the extra cell that write corrupts the heap.
        const int slotsWithSink = totalSlots + 1;
        std::vector<double> outputs(slotsWithSink, 0.0);
        // Sibling lanes, allocated only when the layout needs them.
        std::vector<double> outputsImag(sigLayout.hasComplex ? slotsWithSink : 0, 0.0);
        std::vector<long long> outputsI64(sigLayout.hasExact64 ? slotsWithSink : 0, 0);

        SimCtx ctx { blocks, inputIds, outputBase, labelSinks, nameToId, blockState, outputs,
            variables, dt, 0.0 };
        // Final simulated time; handlers (e.g. an FMU block) must not advance past it.
        ctx.tStart = topo.tStart;
        ctx.tEnd = topo.tStart + samples * dt;
        ctx.sigs = &sigLayout.sigs;
        ctx.portBase = &sigLayout.portBase;
        ctx.inputSigs = &sigLayout.inputSigs;
        if (sigLayout.hasComplex) {
            ctx.outputsImag = &outputsImag;
        }
        if (sigLayout.hasExact64) {
            ctx.outputsI64 = &outputsI64;
        }
        ctx.busRegistry = &busRegistry;
        // Out-of-band warning/error channel for block handlers.
        SimDiagnostics diagnostics;
        ctx.diag = &diagnostics;
        // Diagram base directory, used to resolve relative asset paths (e.g. FMU packages).
        // Empty for an unsaved diagram.
        std::string baseDirStr;
        if (diagram.contains("baseDir") && diagram["baseDir"].is_string()) {
            baseDirStr = diagram["baseDir"].get<std::string>();
        }
        ctx.baseDir = &baseDirStr;
        const std::map<std::string, std::string> exampleRoots = packagedExampleRoots();
        ctx.exampleRoots = &exampleRoots;
        // Read the tolerance before INIT: a block whose init uses it (an FMU's
        // enterInitializationMode) must not get the FMU internal default.
        if (diagram.contains("relTol") && diagram["relTol"].is_number()) {
            ctx.relTol = diagram["relTol"].get<double>();
        }

        if (auto early = runInitPhase(
                ctx, blocks, blockState, reg, variables, initIdx, diagnostics, inputIds)) {
            return *early;
        }

        const std::vector<DashboardBindingDiagnostic> dashboardBindingErrors
            = validateDashboardBindings(blocks, blockState, variables);
        if (!dashboardBindingErrors.empty()) {
            std::string reason;
            std::string errorBlocks = "\"errorBlocks\":[";
            for (size_t i = 0; i < dashboardBindingErrors.size(); ++i) {
                if (i > 0) {
                    reason += "; ";
                    errorBlocks += ",";
                }
                reason += dashboardBindingErrors[i].message;
                errorBlocks += json(dashboardBindingErrors[i].blockId).dump();
            }
            errorBlocks += "]";
            const std::vector<double> noTime;
            return buildOutputJson(
                "error", reason, noTime, blocks, blockState, inputIds, errorBlocks);
        }

        // hasFunctionCall gates the solver path below.
        const bool hasFunctionCall
            = wireFunctionCalls(ctx, blocks, blockState, reg, sigLayout, inputIds, totalSlots);

        auto resolveLabelSources = [&]() -> bool {
            return resolveLabelSourcesOnce(
                blocks, labelSinks, nameToId, inputIds, outputBase, sigLayout, outputs);
        };

        const ProgressPacing pacing = computeProgressPacing(diagram, blocks, reg, chunkSize);
        const bool useRealTime = pacing.useRealTime;

        // Progress deltas are published on a wall-clock cadence (100 ms by default,
        // 'progressPeriodMs' overrides it, mainly for tests). Counters are reset per run.
        simProgressCounters() = SimProgressCounters {};
        long long progressPeriodNs = ProgressPublishScheduler::kDefaultPeriodNs;
        if (diagram.contains("progressPeriodMs") && diagram["progressPeriodMs"].is_number()) {
            const double ms = diagram["progressPeriodMs"].get<double>();
            if (ms > 0.0) {
                progressPeriodNs = (long long)(ms * 1e6);
            }
        }
        ProgressDeltaSession progressSession { ProgressPublishScheduler { progressPeriodNs } };
        const bool profileProgress = diagram.contains("profileProgress")
            && diagram["profileProgress"].is_boolean() && diagram["profileProgress"].get<bool>();
        // With profileProgress and no consumer, attach a no-op sink so the publish path
        // is exercised from headless tests.
        SimProgressCallback effectiveOnProgress = onProgress;
        if (!effectiveOnProgress && profileProgress && pacing.progressEnabled) {
            effectiveOnProgress = [](const std::string&) { };
        }
        const bool progressActive = pacing.progressEnabled && effectiveOnProgress;
        ProgressDeltaSession* progressPtr = progressActive ? &progressSession : nullptr;

        // Reject a configuration the engine cannot honour instead of replacing it: a
        // clamped sampleTime of 0 would give 300001 samples for a 0.3 s run. The error
        // names the wrong field.
        {
            const std::vector<double> noTime;
            const std::string badSolver = unknownSolverName(diagram);
            if (!badSolver.empty()) {
                return buildOutputJson("error",
                    "unknown solver '" + badSolver + "'; expected one of "
                        + acceptedSolverNamesText(),
                    noTime, blocks, blockState, inputIds, "");
            }
            // Variable-step configuration (MinStep, InitialStep, ZeroCrossControl):
            // a wrong value is an error naming the field, never a silent default.
            for (const char* key : { "minStep", "initialStep" }) {
                if (diagram.contains(key) && !diagram[key].is_null()
                    && !(diagram[key].is_number() && diagram[key].get<double>() >= 0.0)) {
                    return buildOutputJson("error",
                        std::string("'") + key + "' must be a number greater than or equal to 0",
                        noTime, blocks, blockState, inputIds, "");
                }
            }
            if (diagram.contains("minStep") && diagram["minStep"].is_number()
                && diagram.contains("maxStep") && diagram["maxStep"].is_number()
                && diagram["maxStep"].get<double>() > 0.0
                && diagram["minStep"].get<double>() > diagram["maxStep"].get<double>()) {
                return buildOutputJson("error", "'minStep' must not be greater than 'maxStep'",
                    noTime, blocks, blockState, inputIds, "");
            }
            {
                const std::string cfgErr = solverConfigError(diagram);
                if (!cfgErr.empty()) {
                    return buildOutputJson(
                        "error", cfgErr, noTime, blocks, blockState, inputIds, "");
                }
            }
            if (diagram.contains("zeroCrossControl") && !diagram["zeroCrossControl"].is_null()
                && !(diagram["zeroCrossControl"].is_string()
                    && isZeroCrossControlValue(diagram["zeroCrossControl"].get<std::string>()))) {
                return buildOutputJson("error",
                    "'zeroCrossControl' must be 'UseLocalSettings', 'EnableAll' or 'DisableAll'",
                    noTime, blocks, blockState, inputIds, "");
            }
            // Timing fields are numbers in the format: a text value ("10") used to
            // be ignored silently (10 s, 0.01 s). Reject it and name the field.
            for (const char* key :
                { nflow::kSampleTime, nflow::kDuration, nflow::kRuntime, "startTime" }) {
                if (diagram.contains(key) && !diagram[key].is_number() && !diagram[key].is_null()) {
                    return buildOutputJson("error", std::string("'") + key + "' must be a number",
                        noTime, blocks, blockState, inputIds, "");
                }
            }
            auto nonPositive = [&](const char* key) {
                return diagram.contains(key) && diagram[key].is_number()
                    && !(diagram[key].get<double>() > 0.0);
            };
            for (const char* key : { nflow::kSampleTime, nflow::kDuration, nflow::kRuntime }) {
                if (nonPositive(key)) {
                    return buildOutputJson("error",
                        std::string("'") + key + "' must be greater than zero", noTime, blocks,
                        blockState, inputIds, "");
                }
            }
            if (diagram.contains("startTime") && diagram["startTime"].is_number()) {
                const double tStart = diagram["startTime"].get<double>();
                double tStop = 10.0;
                if (diagram.contains(nflow::kDuration) && diagram[nflow::kDuration].is_number()) {
                    tStop = diagram[nflow::kDuration].get<double>();
                } else if (diagram.contains(nflow::kRuntime)
                    && diagram[nflow::kRuntime].is_number()) {
                    tStop = diagram[nflow::kRuntime].get<double>();
                }
                if (!(tStop > tStart)) {
                    return buildOutputJson("error",
                        "the stop time must be greater than the start time 'startTime'", noTime,
                        blocks, blockState, inputIds, "");
                }
            }
            const std::string structureError = diagramStructureError(diagram);
            if (!structureError.empty()) {
                return buildOutputJson(
                    "error", structureError, noTime, blocks, blockState, inputIds, "");
            }
        }

        const SimRunConfig runCfg = buildRunConfig(diagram);
        const bool iterativeCoupling = runCfg.iterativeCoupling;
        const int couplingMaxIter = runCfg.couplingMaxIter;
        const double couplingTol = runCfg.couplingTol;
        const bool couplingNewton = runCfg.couplingNewton;

        // Physical islands use the IDAS residual form only under 'dae'/'idas'. The other
        // loops run them in the embedded implicit-step mode: DERIVATIVE freezes the island
        // slice and OUTPUT advances it once per major step.
        ctx.islandImplicitStep = !isDaeSolver(runCfg.solverName);

        using Clock = std::chrono::steady_clock;
        Clock::time_point simWallStart = Clock::now();
        Clock::duration pauseOffset {}; // accumulates time spent paused
        // The first interim frame is due one full period after the start, so a run shorter
        // than a period emits none.
        progressSession.scheduler.start(
            std::chrono::duration_cast<std::chrono::nanoseconds>(simWallStart.time_since_epoch())
                .count());

        auto applySimEvents
            = [&]() { applyQueuedSimEvents(blocks, blockState, variables, &diagnostics); };

        // An absent or "discrete" solver uses the fused fixed-step loop. The RHS-based
        // solver loop serves the native fixed-step RK steppers (ode1..ode5), the native
        // variable-step ode23 / ode45 and the variable-step CVODES / IDAS backends.
        const std::string& solverName = runCfg.solverName;
        const bool solverIsFixedRk = runCfg.solverIsFixedRk;
        // A fixed-step RK stepper with nothing to integrate runs the fixed-step loop: with
        // an empty state vector every stage is a no-op, so the trajectory is the same.
        // A variable-step solver keeps the solver loop, which integrates a placeholder
        // state so it still locates the event instants between samples.
        const bool noContinuousState
            = (buildStateLayout(blocks, blockState, reg, variables).totalContinuous == 0);
        const bool useSolverLoop = runCfg.useSolverLoop && !(solverIsFixedRk && noContinuousState);

        std::vector<double> time;
        time.reserve(samples + 1);

        bool algLoopFailed = false;
        double algLoopTime = 0.0;
        std::vector<int> algFailBlocks; // blocks of the offending loop, for the diagnostic

        auto cancelledResult = [&]() -> std::string {
            return buildOutputJson("error", "cancelled", time, blocks, blockState, inputIds, "");
        };

        // Multi-rate: a block whose "SampleTime" is slower than the base step updates every
        // round(Ts/dt) samples and holds its output between hits. Absent or <= base step
        // gives rate 1. Shared by the fixed-step loop and the solver loop's discrete-update
        // pass.
        std::vector<int> updateRate(blocks.size(), 1);
        if (auto early = computeUpdateRates(
                blocks, dt, updateIdx, algIdx, updateRate, time, blockState, inputIds)) {
            return *early;
        }

        // Defined after updateRate so it captures the rate table (sub-rate feedthrough
        // sample-and-hold).
        auto solveAlgebraicSystem = [&]() -> bool {
            return solveAlgebraic(ctx, blocks, reg, algOrdered, algIdx, algComponents, outputBase,
                sigLayout, outputs, hasLabelBlocks, resolveLabelSources, algFailBlocks, updateRate);
        };

        // Coordinated FMU initialization: connected FMUs settle their initial
        // values while still in initialization mode, before the first step.
        ctx.t = ctx.tStart;
        runCoordinatedFmuInitialization(
            ctx, outputIdx, reg, needsAlgebraicSolve,
            [&solveAlgebraicSystem]() { solveAlgebraicSystem(); }, couplingMaxIter, couplingTol);

        if (useSolverLoop) {
            // algLoopFailed and stopRequested are set through the shared references and handled
            // after this block.
            SolverLoopCtx slc { ctx, blocks, reg, blockState, variables, inputIds, outputIdx,
                algOrdered, afterStepIdx, outputs, time, dt, samples, solverName, solverIsFixedRk,
                hasFunctionCall, diagram, algLoopFailed, algLoopTime, progressPtr,
                effectiveOnProgress, isCancelled, isPaused, useRealTime, simWallStart, pauseOffset,
                applySimEvents, solveAlgebraicSystem, resolveLabelSources, cancelledResult,
                updateRate };
            if (auto early = runSolverLoop(slc)) {
                return *early;
            }
        } else {
            FixedStepLoopCtx fsc { ctx, blocks, reg, sigLayout, outputs, outputBase, blockState,
                inputIds, algOrdered, outputIdx, afterStepIdx, updateIdx, time, dt, samples,
                needsAlgebraicSolve, algLoopFailed, algLoopTime, progressPtr, effectiveOnProgress,
                isCancelled, isPaused, useRealTime, simWallStart, pauseOffset, iterativeCoupling,
                couplingMaxIter, couplingTol, couplingNewton, solveAlgebraicSystem, applySimEvents,
                cancelledResult, updateRate, sched.eventIdx };
            fsc.onlySampleHits = (solverName == "VariableStepDiscrete");
            if (auto early = runFixedStepLoop(fsc)) {
                return *early;
            }
        } // end legacy fixed-step path (else of useSolverLoop)

        // A fatal structured diagnostic (e.g. a lookup with DiagnosticForOutOfRangeInput =
        // Error) ends the run with an error naming the block.
        if (diagnostics.aborted()) {
            for (const auto& d : diagnostics.all()) {
                if (!d.fatal) {
                    continue;
                }
                json err;
                err["status"] = "error";
                std::string reason = d.message;
                if (!d.blockId.empty()) {
                    reason += " (block '" + d.blockId + "')";
                }
                err["reason"] = reason;
                err["errorBlocks"] = json::array();
                if (!d.blockId.empty()) {
                    err["errorBlocks"].push_back(d.blockId);
                }
                return err.dump();
            }
        }

        // Failed assertions that do not stop the run (Assertion with
        // StopWhenAssertionFail off): one entry per block, with the message and
        // the time of the first failure and the number of failed steps. sim()
        // turns them into Nelson warnings. Other non-fatal diagnostics keep
        // their current reporting.
        {
            std::map<std::string, size_t> seen;
            for (const auto& d : diagnostics.all()) {
                if (d.fatal
                    || (d.code != "assertionFailed" && d.code != "consecutiveZeroCrossings")) {
                    continue;
                }
                const std::string key = d.code + "|" + d.blockId;
                auto it = seen.find(key);
                if (it != seen.end()) {
                    json& w = runWarnings[it->second];
                    w["count"] = w["count"].get<int>() + 1;
                    continue;
                }
                seen.emplace(key, runWarnings.size());
                json w = { { "code", d.code }, { "message", d.message } };
                if (!d.blockId.empty()) {
                    w["blockId"] = d.blockId;
                }
                w["time"] = d.time;
                w["count"] = 1;
                runWarnings.push_back(std::move(w));
            }
        }

        std::string finalResult
            = buildFinalResult(algLoopFailed, algLoopTime, algFailBlocks, algIdx, blocks, time,
                blockState, inputIds, sigLayout, outputs, outputsImag, outputsI64, busRegistry);

        // Run warnings (a substituted solver): listed in the result so sim() and the
        // editor report them.
        if (!runWarnings.empty() && !finalResult.empty() && finalResult.back() == '}') {
            finalResult.pop_back();
            finalResult += ",\"warnings\":" + runWarnings.dump() + "}";
        }

        // With "profileProgress": true in the diagram, append the per-run counters to the
        // final payload so tests can assert the cadence and the partial volume.
        SimProgressCounters& pc = simProgressCounters();
        pc.steps = (long long)time.size();
        pc.finalBytes = (long long)finalResult.size();
        if (diagram.contains("profileProgress") && diagram["profileProgress"].is_boolean()
            && diagram["profileProgress"].get<bool>() && !finalResult.empty()
            && finalResult.back() == '}') {
            finalResult.pop_back();
            finalResult += ",\"progressStats\":{\"steps\":" + std::to_string(pc.steps)
                + ",\"publishChecks\":" + std::to_string(pc.publishChecks)
                + ",\"publishesSent\":" + std::to_string(pc.publishesSent)
                + ",\"partialBytes\":" + std::to_string(pc.partialBytes)
                + ",\"finalBytes\":" + std::to_string(pc.finalBytes)
                + ",\"partialBuildNs\":" + std::to_string(pc.partialBuildNs)
                + ",\"samplesSerialized\":" + std::to_string(pc.samplesSerialized) + "}}";
        }
        return finalResult;
    }
    //=============================================================================
} // namespace NFlow
//=============================================================================
} // namespace Nelson
//=============================================================================
