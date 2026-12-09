//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "SimEngineSolverLoop.hpp"
#include "SolverBackend.hpp"
#include "StateLayout.hpp"
#include "FieldNames.hpp"
#include "SimEngineAlgebraic.hpp"
#include "SimEngineRuntime.hpp"
#include "NFlowSolverNames.hpp"
#include "NFlowSolverConfig.hpp"
#include "SparseFdJacobian.hpp"
#include <algorithm>
#include <cmath>
#include <chrono>
#include <memory>
#include <thread>
//=============================================================================
namespace Nelson::NFlow {
//=============================================================================
std::optional<std::string>
runSolverLoop(SolverLoopCtx& c)
{
    SimCtx& ctx = c.ctx;
    std::vector<Block>& blocks = c.blocks;
    BlockRegistry& reg = c.reg;
    std::vector<BlockState>& blockState = c.blockState;
    const std::unordered_map<std::string, double>& variables = c.variables;
    const std::vector<std::vector<int>>& inputIds = c.inputIds;
    const std::vector<int>& outputIdx = c.outputIdx;
    const std::vector<int>& algOrdered = c.algOrdered;
    const std::vector<int>& afterStepIdx = c.afterStepIdx;
    std::vector<double>& outputs = c.outputs;
    std::vector<double>& time = c.time;
    const double dt = c.dt;
    const int samples = c.samples;
    const std::string& solverName = c.solverName;
    const bool solverIsFixedRk = c.solverIsFixedRk;
    const bool hasFunctionCall = c.hasFunctionCall;
    const nlohmann::json& diagram = c.diagram;
    bool& algLoopFailed = c.algLoopFailed;
    double& algLoopTime = c.algLoopTime;
    std::function<bool()>& isCancelled = c.isCancelled;
    std::function<bool()>& solveAlgebraicSystem = c.solveAlgebraicSystem;
    std::function<bool()>& resolveLabelSources = c.resolveLabelSources;
    std::function<std::string()>& cancelledResult = c.cancelledResult;
    // Function-call generators fire from ALGEBRAIC, which also runs inside the
    // side-effect-free rhs / zero-crossing evaluations; ctx.sideEffectFree makes
    // invokeSubsystem a no-op there, so callees fire only in recordAt.
    (void)hasFunctionCall;
    // Continuous states are integrated by the backend (CVODES or the native
    // fixed-step RK); purely discrete blocks (UPDATE without DERIVATIVE)
    // advance once per output sample.
    std::vector<int> derivIdx;
    std::vector<int> zcIdx;
    std::vector<int> eventIdx;
    std::vector<int> discreteUpdateIdx;
    for (int i = 0; i < (int)blocks.size(); ++i) {
        const bool hasDeriv = reg.hasPhase(blocks[i].type, Phase::DERIVATIVE);
        if (hasDeriv) {
            derivIdx.push_back(i);
        }
        if (reg.hasPhase(blocks[i].type, Phase::ZERO_CROSSING)) {
            zcIdx.push_back(i);
        }
        if (reg.hasPhase(blocks[i].type, Phase::EVENT)) {
            eventIdx.push_back(i);
        }
        // Continuous blocks stay out of the discrete UPDATE pass: their fused
        // Euler/RK4 UPDATE would double-integrate what the solver advances.
        // Blocks holding BOTH kinds of state stay in it and skip the
        // solver-owned part themselves: a subsystem (discrete inner blocks),
        // a pid (the previous input of its derivative term), an integrator
        // with an external reset (the reset writes the IC back into x).
        const bool resettableIntegrator = blocks[i].type == "Integrator"
            && asJson(blocks[i].params).contains("ExternalReset")
            && asJson(blocks[i].params)["ExternalReset"].is_string()
            && asJson(blocks[i].params)["ExternalReset"].get<std::string>() != "none";
        const bool isSubsystem = (blocks[i].type == "SubSystem" || blocks[i].type == "PID1dof"
            || resettableIntegrator);
        if ((!hasDeriv || isSubsystem) && reg.hasPhase(blocks[i].type, Phase::UPDATE)) {
            discreteUpdateIdx.push_back(i);
        }
    }
    StateLayout layout = buildStateLayout(blocks, blockState, reg, variables);
    // A diagram without continuous states still runs under a variable-step solver:
    // the solver integrates one placeholder state of derivative 0 that no block owns,
    // so it can still stop at the zero crossings and events between output points.
    const bool placeholderState = (layout.totalContinuous == 0);
    const int nx = placeholderState ? 1 : layout.totalContinuous;
    const int ng = layout.totalZeroCrossings;
    std::vector<double> gvec(static_cast<size_t>(ng > 0 ? ng : 1), 0.0);
    // Algebraic states (physicalIsland, planarMechanicalIsland, `constraint`)
    // form a DAE the explicit backends cannot integrate: a constraint residual
    // taken as a derivative silently diverges. Only the native steppers accept
    // a physicalIsland, which they advance with an embedded implicit step
    // (SimCtx::islandImplicitStep); everything else is rejected towards 'dae'.
    const bool daeBackend = isDaeSolver(solverName);
    if (!daeBackend) {
        std::vector<double> idProbe(static_cast<size_t>(nx), 1.0);
        fillDaeIds(blocks, blockState, reg, variables, idProbe);
        const bool nativeBackend = solverIsFixedRk || isNativeVariableStepSolver(solverName);
        std::string offenderId;
        std::string offenderType;
        bool offenderIsIsland = false;
        std::function<void(const std::vector<Block>&, const std::vector<BlockState>&)> scanAlgebraic
            = [&](const std::vector<Block>& bs, const std::vector<BlockState>& states) {
                  for (const Block& blk : bs) {
                      const BlockState& bst = states[static_cast<size_t>(blk.nid)];
                      if (bst.xOffset >= 0 && bst.xLength > 0 && offenderId.empty()) {
                          bool hasAlg = false;
                          for (int k = 0; k < bst.xLength && bst.xOffset + k < nx; ++k) {
                              if (idProbe[static_cast<size_t>(bst.xOffset + k)] < 0.5) {
                                  hasAlg = true;
                                  break;
                              }
                          }
                          const bool island = (blk.type == "physicalIsland");
                          if (hasAlg && !(island && nativeBackend)) {
                              offenderId = blk.id;
                              offenderType = blk.type;
                              offenderIsIsland = island;
                          }
                      }
                      if (bst.subsystem) {
                          scanAlgebraic(bst.subsystem->blocks, bst.subsystem->blockStateVec);
                          for (const auto& rep : bst.subsystem->feReplicas) {
                              if (rep) {
                                  scanAlgebraic(rep->blocks, rep->blockStateVec);
                              }
                          }
                      }
                  }
              };
        scanAlgebraic(blocks, blockState);
        if (!offenderId.empty()) {
            std::string reason = "solver '" + solverName
                + "' cannot integrate the algebraic (DAE) states of block '" + offenderId + "' ("
                + offenderType + "); use solver 'dae'";
            if (offenderIsIsland) {
                reason += std::string(", or a native solver (") + nativeSolverNamesText()
                    + ") which advances a physical island with an embedded implicit step";
            }
            return buildOutputJson("error", reason, time, blocks, blockState, inputIds, "");
        }
    }
    std::vector<double> xvec(static_cast<size_t>(nx), 0.0);
    std::vector<double> xdotvec(static_cast<size_t>(nx), 0.0);
    // Initial continuous state; inner blocks carry global xOffsets, so a
    // subsystem-wrapped integrator seeds x0 like a top-level one.
    std::function<void(const std::vector<Block>&, const std::vector<BlockState>&)> gatherStates
        = [&](const std::vector<Block>& bs, const std::vector<BlockState>& states) {
              for (int i = 0; i < (int)bs.size(); ++i) {
                  const BlockState& st = states[static_cast<size_t>(bs[i].nid)];
                  if (st.xOffset >= 0) {
                      if (bs[i].type == "TransferFcn") {
                          for (int k = 0; k < st.xLength && k < (int)st.tfState.size(); ++k) {
                              xvec[static_cast<size_t>(st.xOffset + k)] = st.tfState[k];
                          }
                      } else if (!st.vec.empty()) {
                          for (int k = 0; k < st.xLength && k < (int)st.vec.size(); ++k) {
                              xvec[static_cast<size_t>(st.xOffset + k)] = st.vec[k];
                          }
                      } else {
                          xvec[static_cast<size_t>(st.xOffset)] = st.scalar;
                      }
                  }
                  if (st.subsystem) {
                      gatherStates(st.subsystem->blocks, st.subsystem->blockStateVec);
                      // for-each replicas: independent initial conditions per channel
                      for (const auto& rep : st.subsystem->feReplicas) {
                          if (rep) {
                              gatherStates(rep->blocks, rep->blockStateVec);
                          }
                      }
                  }
              }
          };
    gatherStates(blocks, blockState);

    SolverOptions sopts;
    sopts.name = solverName;
    if (solverIsFixedRk) {
        sopts.fixedStep = dt;
    }
    if (diagram.contains("relTol") && diagram["relTol"].is_number()) {
        sopts.relTol = diagram["relTol"].get<double>();
    }
    if (diagram.contains("absTol") && diagram["absTol"].is_number()) {
        sopts.absTol = { diagram["absTol"].get<double>() };
    }
    if (diagram.contains("maxStep") && diagram["maxStep"].is_number()) {
        sopts.maxStep = diagram["maxStep"].get<double>();
    }
    // Development flag (to be removed when the defaults switch): with
    // NFLOW_STANDARD_SOLVER_DEFAULTS=1 a variable-step solver without RelTol /
    // MaxStep in the model uses the documented defaults of the de facto
    // standard, RelTol = 1e-3 and MaxStep = (StopTime - StartTime) / 50,
    // instead of NFlow's RelTol = 1e-6 and an unbounded step.
    if (!solverIsFixedRk && standardSolverDefaultsEnabled()) {
        if (!(diagram.contains("relTol") && diagram["relTol"].is_number())) {
            sopts.relTol = 1e-3;
        }
        if (!(diagram.contains("maxStep") && diagram["maxStep"].is_number())) {
            const double span = static_cast<double>(samples) * dt;
            if (span > 0.0) {
                sopts.maxStep = span / 50.0;
            }
        }
    }
    // MinStep / InitialStep (validated >= 0 by runSimulation): variable-step only,
    // a fixed-step stepper advances by the base step.
    if (!solverIsFixedRk) {
        if (diagram.contains("minStep") && diagram["minStep"].is_number()) {
            sopts.minStep = diagram["minStep"].get<double>();
        }
        if (diagram.contains("initialStep") && diagram["initialStep"].is_number()) {
            sopts.initStep = diagram["initialStep"].get<double>();
        }
        // MaxOrder bounds the order of the variable-order BDF methods (the stiff
        // CVODES solver and IDAS); the other methods have a fixed order.
        if (diagram.contains("maxOrder") && diagram["maxOrder"].is_number()
            && (solverName == "variableStiff" || solverName == "cvodesBdf"
                || isDaeSolver(solverName))) {
            sopts.maxOrder = static_cast<int>(diagram["maxOrder"].get<double>());
        }
        sopts.maxConsecutiveMinStep
            = static_cast<int>(solverConfigNumber(diagram, "maxConsecutiveMinStep", 1.0));
    }

    SimDiagnostic bdiag;
    std::unique_ptr<ISolverBackend> backend = makeSolverBackend(sopts, bdiag);
    if (!backend) {
        // The CVODES backends are registered by the ode_solvers module when it
        // loads: name them in the hint instead of a bare "unavailable".
        std::string hint;
        if (isCvodesSolver(solverName) || isDaeSolver(solverName)) {
            hint = std::string(" The variable-step solvers are provided by the 'ode_solvers'"
                               " module (CVODES / IDAS); load it, or use a native solver (")
                + nativeSolverNamesText() + ").";
        }
        return buildOutputJson("error", "solver backend unavailable: " + bdiag.message + hint, time,
            blocks, blockState, inputIds, "");
    }

    OdeProblem problem;
    problem.nx = nx;
    problem.ng = ng;
    problem.x0 = xvec;
    // A triggered subsystem's control surface reports only its configured edge;
    // blocks without the metadata hook keep direction 0 (both).
    if (ng > 0) {
        problem.rootDirection.assign(static_cast<size_t>(ng), 0);
        fillRootDirections(blocks, blockState, reg, variables, problem.rootDirection);
    }
    // A control-edge surface reads a SIGNAL (its trigger port), so the roots
    // callback must refresh the algebraic chain feeding it; gated to keep the
    // cheaper roots evaluation otherwise.
    bool zcReadsSignals = false;
    {
        // nids are indexed level by level: the recursion must carry the inner state vector,
        // or an inner nid looked up in the outer states recurses into the same subsystem
        // forever.
        std::function<bool(const std::vector<Block>&, const std::vector<BlockState>&)>
            anyCtrlSurface
            = [&](const std::vector<Block>& bs, const std::vector<BlockState>& sts) -> bool {
            for (const Block& bb : bs) {
                if (bb.type == "SubSystem" && asJson(bb.params).contains("controlPort")
                    && asJson(bb.params)["controlPort"].is_object()) {
                    const std::string kind
                        = asJson(bb.params)["controlPort"].value("kind", std::string());
                    if (kind == "trigger" || kind == "enableTrigger") {
                        return true;
                    }
                }
                // A comparator's zero-crossing surface (lhs - rhs) also reads
                // signals, so the roots callback must refresh the algebraic chain
                // feeding it (a carrier / duty routed through gains, or a duty
                // produced by a pid in ALGEBRAIC) before the surface is sampled.
                if (bb.type == "RelationalOperator") {
                    return true;
                }
                const size_t idx = static_cast<size_t>(bb.nid);
                if (idx >= sts.size()) {
                    continue;
                }
                const BlockState& bst = sts[idx];
                if (bst.subsystem
                    && anyCtrlSurface(bst.subsystem->blocks, bst.subsystem->blockStateVec)) {
                    return true;
                }
            }
            return false;
        };
        zcReadsSignals = (ng > 0) && anyCtrlSurface(blocks, blockState);
    }
    if (ng > 0) {
        // Surfaces not localised on the fixed-step path: a fixed-step stepper
        // cannot land between samples, and stopping AT the instant would make the
        // result depend on whether it falls on the sample grid. This covers a
        // TIME-only surface (a step source) and a comparator surface (lhs - rhs
        // of a RelationalOperator), both held constant so they never change sign.
        // State events keep their localisation.
        std::vector<int> timeOnlyG;
        if (solverIsFixedRk) {
            std::function<void(const std::vector<Block>&, const std::vector<BlockState>&)> collect
                = [&](const std::vector<Block>& bs, const std::vector<BlockState>& st) {
                      for (size_t i = 0; i < bs.size() && i < st.size(); ++i) {
                          if ((bs[i].type == "Step" || bs[i].type == "RelationalOperator")
                              && st[i].gOffset >= 0) {
                              for (int k = 0; k < st[i].gLength; ++k) {
                                  timeOnlyG.push_back(st[i].gOffset + k);
                              }
                          }
                          if (st[i].subsystem) {
                              collect(st[i].subsystem->blocks, st[i].subsystem->blockStateVec);
                              for (const auto& rep : st[i].subsystem->feReplicas) {
                                  if (rep) {
                                      collect(rep->blocks, rep->blockStateVec);
                                  }
                              }
                          }
                      }
                  };
            collect(blocks, blockState);
        }
        problem.roots
            = [&, zcReadsSignals, timeOnlyG](double tt, const double* xin, double* gout) -> bool {
            ctx.t = ctx.tStart + tt; // solver time is relative to StartTime
            ctx.x = const_cast<double*>(xin);
            ctx.g = gout;
            ctx.sideEffectFree = true; // pure evaluation: no callee firing
            std::fill(outputs.begin(), outputs.end(), 0.0);
            for (int i : outputIdx) {
                auto fn = reg.getHandler(blocks[i].type);
                if (fn) {
                    fn(ctx, blocks[i], Phase::OUTPUT);
                }
            }
            resolveLabelSources();
            if (zcReadsSignals) {
                // Refresh the algebraic chain, then re-run OUTPUT so feedthrough
                // terms see the solved algebraic blocks (as in rhs / recordAt).
                solveAlgebraicSystem();
                for (int i : outputIdx) {
                    auto fn = reg.getHandler(blocks[i].type);
                    if (fn) {
                        fn(ctx, blocks[i], Phase::OUTPUT);
                    }
                }
                resolveLabelSources();
            }
            for (int i : zcIdx) {
                auto fn = reg.getHandler(blocks[i].type);
                if (fn) {
                    fn(ctx, blocks[i], Phase::ZERO_CROSSING);
                }
            }
            for (int gi : timeOnlyG) {
                gout[gi] = -1.0; // known instant: crossed, not localised
            }
            return true;
        };
    }
    // ZeroCrossControl 'DisableAll': the backend gets no surfaces, so it never
    // stops between steps to locate a crossing; the surfaces are checked at each
    // major (output) step instead and an event fires there. 'UseLocalSettings'
    // and 'EnableAll' locate every crossing (no block has a local setting).
    // EnableFixedStepZeroCrossing 'off': a fixed-step solver does not locate
    // the crossings either; they are checked at each major step the same way.
    // Absent: 'on' (the crossings are located), or 'off' with the development
    // flag NFLOW_STANDARD_SOLVER_DEFAULTS=1 (the default of the de facto standard).
    const bool fixedStepZcOff = solverIsFixedRk
        && solverConfigString(diagram, "enableFixedStepZeroCrossing",
               standardSolverDefaultsEnabled() ? "off" : "on")
            == "off";
    const bool zcDisabled = (ng > 0)
        && (fixedStepZcOff
            || (diagram.contains("zeroCrossControl") && diagram["zeroCrossControl"].is_string()
                && diagram["zeroCrossControl"].get<std::string>() == "DisableAll"));
    std::function<bool(double, const double*, double*)> majorStepRoots;
    std::vector<int> majorRootDirection;
    if (zcDisabled) {
        majorStepRoots = problem.roots;
        majorRootDirection = problem.rootDirection;
        problem.roots = nullptr;
        problem.ng = 0;
        problem.rootDirection.clear();
    }
    problem.rhs = [&](double tt, const double* xin, double* xdotout) -> bool {
        ctx.t = ctx.tStart + tt; // solver time is relative to StartTime
        ctx.x = const_cast<double*>(xin);
        ctx.xdot = xdotout;
        ctx.nx = nx;
        ctx.sideEffectFree = true; // rhs is a pure evaluation: no callee firing
        if (placeholderState) {
            xdotout[0] = 0.0;
        }
        std::fill(outputs.begin(), outputs.end(), 0.0);
        for (int i : outputIdx) {
            auto fn = reg.getHandler(blocks[i].type);
            if (fn) {
                fn(ctx, blocks[i], Phase::OUTPUT);
            }
        }
        resolveLabelSources();
        // Algebraic loops are solved to convergence inside the RHS: a single pass leaves a
        // loop nested in a continuous dynamic wrong.
        if (!solveAlgebraicSystem()) {
            algLoopFailed = true;
            algLoopTime = tt;
            return false; // abort the step; reported after the solve loop
        }
        // Re-run OUTPUT: a feedthrough term (pid kp*u, biproper tf D*u, StateSpace
        // D) reads routing blocks (gain/sum/mux) that register only ALGEBRAIC,
        // i.e. are computed after the first OUTPUT pass; without this the
        // DERIVATIVE below would see a stale zero input.
        for (int i : outputIdx) {
            auto fn = reg.getHandler(blocks[i].type);
            if (fn) {
                fn(ctx, blocks[i], Phase::OUTPUT);
            }
        }
        resolveLabelSources();
        for (int i : derivIdx) {
            auto fn = reg.getHandler(blocks[i].type);
            if (fn) {
                fn(ctx, blocks[i], Phase::DERIVATIVE);
            }
        }
        return true;
    };

    // Initial event: a block with an event due at the start time (an FMU clock
    // ticking at its start) handles it once the signals at the start time are
    // known, before the first output point and before the solver starts.
    {
        std::vector<int> initialEventIdx;
        for (int i : eventIdx) {
            if (reg.metadataOf(blocks[i].type).initialEvent) {
                initialEventIdx.push_back(i);
            }
        }
        if (!initialEventIdx.empty()) {
            ctx.stepIndex = 0;
            std::vector<double> settle(static_cast<size_t>(nx), 0.0);
            problem.rhs(0.0, xvec.data(), settle.data());
            ctx.t = ctx.tStart;
            ctx.x = xvec.data();
            ctx.nx = nx;
            ctx.sideEffectFree = false;
            ctx.initialEvent = true;
            for (int i : initialEventIdx) {
                auto fn = reg.getHandler(blocks[i].type);
                if (fn) {
                    fn(ctx, blocks[i], Phase::EVENT);
                }
            }
            ctx.initialEvent = false;
            problem.x0 = xvec;
        }
    }

    // IDAS residual: a differential state (id = 1) contributes x' - f, an
    // algebraic one (id = 0) contributes g(x), which the block wrote into its
    // xdot slot during DERIVATIVE.
    if (daeBackend && nx > 0) {
        problem.id.assign(static_cast<size_t>(nx), 1.0);
        fillDaeIds(blocks, blockState, reg, variables, problem.id);
        problem.residual
            = [&](double tt, const double* xin, const double* xpin, double* resid) -> bool {
            std::vector<double> f(static_cast<size_t>(nx), 0.0);
            if (!problem.rhs(tt, xin, f.data())) {
                return false;
            }
            for (int i = 0; i < nx; ++i) {
                resid[i] = (problem.id[static_cast<size_t>(i)] > 0.5) ? (xpin[i] - f[i]) : f[i];
            }
            return true;
        };
        // x'0 = f(x0) for differential states, 0 for algebraic ones (IDACalcIC
        // refines them); physical islands may seed their own guess into xvec.
        problem.xp0.assign(static_cast<size_t>(nx), 0.0);
        ctx.initialStateSeed = true;
        problem.rhs(0.0, xvec.data(), problem.xp0.data());
        ctx.initialStateSeed = false;
        problem.x0 = xvec; // carry the seeded guess into the backend
        for (int i = 0; i < nx; ++i) {
            if (problem.id[static_cast<size_t>(i)] < 0.5) {
                problem.xp0[static_cast<size_t>(i)] = 0.0;
            }
        }
    }

    // SolverJacobianMethodControl: 'SparsePerturbation' gives the implicit
    // solvers (ode1be, ode23s, ode23t, ode23tb and the BDF method of CVODES) a
    // finite-difference Jacobian on the sparsity pattern, one RHS call per
    // column group; 'FullPerturbation' keeps the dense finite differences.
    // 'auto' (or absent) is dense, or sparse above 50 states with the
    // development flag NFLOW_STANDARD_SOLVER_DEFAULTS=1. The DAE solver keeps
    // its dense Jacobian.
    {
        const std::string jacMethod
            = solverConfigString(diagram, "solverJacobianMethodControl", "auto");
        const bool implicitSolver = solverName == "ode1be" || solverName == "ode23s"
            || solverName == "ode23t" || solverName == "ode23tb" || solverName == "variableStiff"
            || solverName == "cvodesBdf";
        const bool useSparse = implicitSolver && !daeBackend && nx > 0
            && (jacMethod == "SparsePerturbation"
                || (jacMethod == "auto" && nx > 50 && standardSolverDefaultsEnabled()));
        if (useSparse) {
            auto sparseJac = std::make_shared<SparseFdJacobian>();
            if (!sparseJac->init(problem.rhs, nx, 0.0, xvec.data())) {
                return buildOutputJson("error",
                    "solver init failed: the sparsity pattern of the Jacobian could not be"
                    " computed (RHS failure)",
                    time, blocks, blockState, inputIds, "");
            }
            const SparseFdJacobian::Rhs rhsCopy = problem.rhs;
            problem.jac = [sparseJac, rhsCopy](double tt, const double* xin, double* J) -> bool {
                return sparseJac->evaluate(rhsCopy, tt, xin, nullptr, J);
            };
        }
    }
    // Root location suspended after MaxConsecutiveZCs with 'warning' / 'none':
    // the surfaces read constant until the next output instant, where the
    // solver restarts and location resumes (a chattering model is integrated
    // through instead of restarting at every crossing).
    bool zcSuppressed = false;
    if (problem.roots && problem.ng > 0) {
        const auto rootsCopy = problem.roots;
        const int ngLocal = problem.ng;
        problem.roots = [rootsCopy, ngLocal, &zcSuppressed](
                            double tt, const double* xin, double* gout) -> bool {
            if (zcSuppressed) {
                std::fill(gout, gout + ngLocal, 1.0);
                return true;
            }
            return rootsCopy(tt, xin, gout);
        };
    }
    if (!backend->init(problem, sopts, bdiag)) {
        return buildOutputJson("error", "solver init failed: " + bdiag.message, time, blocks,
            blockState, inputIds, "");
    }
    // DAE: take the IDACalcIC-corrected IC so the t0 sample of an algebraic
    // variable is consistent, not its raw guess. No-op for explicit backends.
    backend->consistentInitialState(xvec.data());

    auto recordAt = [&](double tt, bool afterStep = true) {
        ctx.t = ctx.tStart + tt; // solver time is relative to StartTime
        ctx.x = xvec.data();
        ctx.xdot = xdotvec.data();
        ctx.nx = nx;
        ctx.sideEffectFree = false; // a real pass: a functionCall generator may fire here
        std::fill(outputs.begin(), outputs.end(), 0.0);
        for (int i : outputIdx) {
            auto fn = reg.getHandler(blocks[i].type);
            if (fn) {
                fn(ctx, blocks[i], Phase::OUTPUT);
            }
        }
        resolveLabelSources();
        // Same solve as the rhs: a single ordered pass recorded an algebraic loop at its
        // first iterate while the trajectory itself was right.
        if (!solveAlgebraicSystem()) {
            algLoopFailed = true;
            algLoopTime = tt;
        }
        // Re-run OUTPUT so feedthrough terms reflect the algebraic blocks just
        // solved (as in rhs); generators fire from ALGEBRAIC, so this second
        // pass does not re-fire them.
        for (int i : outputIdx) {
            auto fn = reg.getHandler(blocks[i].type);
            if (fn) {
                fn(ctx, blocks[i], Phase::OUTPUT);
            }
        }
        resolveLabelSources();
        if (!afterStep) {
            return; // evaluated for the discrete update, not an output point
        }
        for (int i : afterStepIdx) {
            auto fn = reg.getHandler(blocks[i].type);
            if (fn) {
                fn(ctx, blocks[i], Phase::AFTER_STEP);
            }
        }
    };

    auto runDiscreteUpdate = [&](double tt) {
        ctx.t = ctx.tStart + tt; // solver time is relative to StartTime
        ctx.sideEffectFree = false;
        for (int i : discreteUpdateIdx) {
            // Multi-rate: a slower block updates only on its sample hit; OUTPUT
            // holds its value between hits.
            const int rate = (i < (int)c.updateRate.size()) ? c.updateRate[i] : 1;
            if (rate > 1 && (ctx.stepIndex % rate) != 0) {
                continue;
            }
            auto fn = reg.getHandler(blocks[i].type);
            if (fn) {
                fn(ctx, blocks[i], Phase::UPDATE);
            }
        }
    };

    // Consecutive zero crossings (chattering): crossings found closer than
    // ConsecutiveZCsStepRelTol * max(1, |t|) after the previous restart count as
    // one sequence; reaching MaxConsecutiveZCs reports MaxConsecutiveZCsMsg.
    const double zcStepRelTol
        = solverConfigNumber(diagram, "consecutiveZCsStepRelTol", 128.0 * 2.220446049250313e-16);
    const long maxConsecutiveZCs
        = static_cast<long>(solverConfigNumber(diagram, "maxConsecutiveZCs", 1000.0));
    const std::string consecutiveZCsMsg
        = solverConfigString(diagram, "maxConsecutiveZCsMsg", "error");
    long zcRun = 0;
    double zcLastRestart = -1.0;
    bool zcWarned = false;

    // Output points (OutputOption / OutputTimes / Refine, variable-step only).
    // Absent: one output per base step (the sample-time grid), as before.
    // RefineOutputTimes with Refine = r: r - 1 more points inside each base step.
    // AdditionalOutputTimes: the grid plus OutputTimes. SpecifiedOutputTimes
    // with OutputTimes: the start time and OutputTimes only (an empty list keeps
    // the grid). The extra points are exact solver stops, not interpolations.
    const std::string outputOption = solverIsFixedRk
        ? std::string()
        : solverConfigString(diagram, "outputOption", std::string());
    std::vector<double> outTimes; // relative to StartTime, sorted, unique
    if (outputOption == "AdditionalOutputTimes" || outputOption == "SpecifiedOutputTimes") {
        for (double ta : solverConfigTimes(diagram, "outputTimes")) {
            const double tr = ta - ctx.tStart;
            if (tr > 1e-12 && tr <= samples * dt + 1e-12) {
                outTimes.push_back(tr);
            }
        }
        std::sort(outTimes.begin(), outTimes.end());
        outTimes.erase(std::unique(outTimes.begin(), outTimes.end(),
                           [](double a, double b) { return std::fabs(a - b) < 1e-12; }),
            outTimes.end());
    }
    const bool specifiedOnly = (outputOption == "SpecifiedOutputTimes") && !outTimes.empty();
    const int refine = (outputOption == "RefineOutputTimes")
        ? std::max(1, static_cast<int>(solverConfigNumber(diagram, "refine", 1.0)))
        : 1;
    auto isOutputGridPoint = [&](double tg) -> bool {
        if (!specifiedOnly) {
            return true;
        }
        for (double to : outTimes) {
            if (std::fabs(to - tg) < 1e-12) {
                return true;
            }
        }
        return false;
    };
    auto extraOutputTimes = [&](double ta, double tb) -> std::vector<double> {
        std::vector<double> out;
        for (int j = 1; j < refine; ++j) {
            out.push_back(ta + (tb - ta) * static_cast<double>(j) / refine);
        }
        for (double to : outTimes) {
            if (to > ta + 1e-12 && to < tb - 1e-12) {
                out.push_back(to);
            }
        }
        std::sort(out.begin(), out.end());
        return out;
    };

    ctx.stepIndex = 0;
    recordAt(0.0);
    runDiscreteUpdate(0.0);
    time.push_back(ctx.tStart);
    double tReached = 0.0;

    // ZeroCrossControl 'DisableAll': surface values at the last major step.
    std::vector<double> gMajorPrev;
    std::vector<double> gMajorNow;
    if (zcDisabled) {
        gMajorPrev.assign(static_cast<size_t>(ng), 0.0);
        gMajorNow.assign(static_cast<size_t>(ng), 0.0);
        majorStepRoots(0.0, xvec.data(), gMajorPrev.data());
    }
    auto majorStepCrossed = [&]() -> bool {
        for (int i = 0; i < ng; ++i) {
            const double a = gMajorPrev[static_cast<size_t>(i)];
            const double b = gMajorNow[static_cast<size_t>(i)];
            const bool sameSign = (a < 0.0 && b < 0.0) || (a > 0.0 && b > 0.0) || (a == b);
            if (sameSign || (a == 0.0)) {
                continue;
            }
            const int dir = (b > a) ? 1 : -1;
            const int want = (i < (int)majorRootDirection.size())
                ? majorRootDirection[static_cast<size_t>(i)]
                : 0;
            if (want == 0 || want == dir) {
                return true;
            }
        }
        return false;
    };

    // DAE only: an implicit multistep corrector cannot solve the residual across
    // a hard source jump (step, square/pulse edges), so integration stops just
    // before each known switching instant and cold-restarts there (IDACalcIC).
    std::vector<double> discInstants;
    const bool useDiscStops = daeBackend;
    if (useDiscStops) {
        const double tEndAll = samples * dt;
        for (const Block& blk : blocks) {
            const BlockMetadata meta = reg.metadataOf(blk.type);
            if (meta.discontinuityInstants) {
                // Instants are absolute; the solver time is relative to StartTime.
                std::vector<double> absInstants;
                meta.discontinuityInstants(
                    blk, variables, ctx.tStart, ctx.tStart + tEndAll, absInstants);
                for (double ti : absInstants) {
                    discInstants.push_back(ti - ctx.tStart);
                }
            }
        }
        std::sort(discInstants.begin(), discInstants.end());
        discInstants.erase(std::unique(discInstants.begin(), discInstants.end(),
                               [](double a, double b) { return std::fabs(a - b) < 1e-12; }),
            discInstants.end());
    }
    const bool hasDisc = !discInstants.empty();
    size_t discPos = 0;
    // A discrete block feeding the continuous part jumps at step boundaries,
    // which a BDF corrector cannot integrate across with a stale history
    // (IDASolve flag -3): reinit at each output step, but only when some
    // continuous-state block actually has a wired signal input.
    bool hasCoupledContinuous = false;
    for (size_t i = 0; i < blocks.size(); ++i) {
        if (blocks[i].inputs > 0 && reg.hasPhase(blocks[i].type, Phase::DERIVATIVE)) {
            hasCoupledContinuous = true;
            break;
        }
    }
    const bool reinitDiscreteDae
        = useDiscStops && !discreteUpdateIdx.empty() && hasCoupledContinuous;
    // Advance the solver to `tout` (relative time), through located roots and
    // scheduled discontinuities. Returns a result JSON when the run stops on an
    // error; an unresolved algebraic loop is seen through algLoopFailed.
    auto advanceUntil = [&](double tout) -> std::optional<std::string> {
        // A multistep method's history is invalid across a jump: cold-restart
        // at every located discontinuity.
        int guard = 0;
        while (tReached < tout - 1e-12 && guard++ < 100000) {
            // Stop a hair before the next scheduled discontinuity so the
            // corrector's last residual still sees the pre-jump source value.
            double tGoal = tout;
            bool stopAtDisc = false;
            double discTime = 0.0;
            double discBack = 0.0;
            if (hasDisc) {
                while (discPos < discInstants.size() && discInstants[discPos] <= tReached + 1e-12) {
                    ++discPos;
                }
                if (discPos < discInstants.size() && discInstants[discPos] <= tout + 1e-12) {
                    discTime = discInstants[discPos];
                    discBack = 1.0e-9 * std::max(1.0, std::fabs(discTime));
                    tGoal = discTime - discBack;
                    if (tGoal <= tReached) {
                        tGoal = discTime; // instants too close together
                    }
                    stopAtDisc = true;
                }
                backend->setStopTime(tGoal);
            }
            AdvanceResult ar = backend->advanceTo(tGoal, xvec.data());
            if (ar.status == AdvanceStatus::Failed) {
                if (algLoopFailed) {
                    break; // an unresolved algebraic loop: reported below
                }
                return buildOutputJson("error",
                    "solver step failed at t=" + doubleToStr(ar.t) + ": " + ar.diagnostic.message,
                    time, blocks, blockState, inputIds, "");
            }
            tReached = ar.t;
            if (ar.status != AdvanceStatus::RootFound && stopAtDisc && tReached >= tGoal - 1e-12) {
                // Restart just PAST the discontinuity: a sign-based square wave
                // still holds its old value exactly at the edge.
                const double tRestart = discTime + discBack;
                // A scheduled source edge is a committed instant, like a located
                // root: run OUTPUT + ALGEBRAIC + EVENT at the post-edge time so a
                // physical island re-latches its mode-held branches (an ideal
                // switch gated by a source that jumps here, a diode at its knee)
                // from the post-edge inputs and hands the reinit a consistent
                // state in the new topology.
                if (!eventIdx.empty()) {
                    ctx.t = ctx.tStart + tRestart;
                    ctx.x = xvec.data();
                    ctx.xdot = xdotvec.data();
                    ctx.nx = nx;
                    ctx.sideEffectFree = false; // committed pass, state may change
                    std::fill(outputs.begin(), outputs.end(), 0.0);
                    for (int i : outputIdx) {
                        auto fn = reg.getHandler(blocks[i].type);
                        if (fn) {
                            fn(ctx, blocks[i], Phase::OUTPUT);
                        }
                    }
                    resolveLabelSources();
                    if (!solveAlgebraicSystem()) {
                        algLoopFailed = true;
                        algLoopTime = tRestart;
                    }
                    for (int i : eventIdx) {
                        auto fn = reg.getHandler(blocks[i].type);
                        if (fn) {
                            fn(ctx, blocks[i], Phase::EVENT);
                        }
                    }
                }
                SimDiagnostic rdiag;
                if (!backend->reinit(tRestart, xvec.data(), rdiag)) {
                    return buildOutputJson("error",
                        "solver reinit failed at t=" + doubleToStr(tRestart) + ": " + rdiag.message,
                        time, blocks, blockState, inputIds, "");
                }
                backend->consistentInitialState(xvec.data());
                tReached = tRestart;
                continue;
            }
            if (ar.status == AdvanceStatus::RootFound) {
                const double window = zcStepRelTol * std::max(1.0, std::fabs(ar.t));
                if (zcLastRestart >= 0.0 && ar.t - zcLastRestart <= window) {
                    ++zcRun;
                } else {
                    zcRun = 1;
                }
                if (zcRun >= maxConsecutiveZCs) {
                    const std::string msg = "the solver found " + std::to_string(zcRun)
                        + " consecutive zero crossings in a small time interval at t="
                        + doubleToStr(ctx.tStart + ar.t)
                        + " (MaxConsecutiveZCs); the model may be chattering";
                    if (consecutiveZCsMsg == "error") {
                        return buildOutputJson(
                            "error", msg, time, blocks, blockState, inputIds, "");
                    }
                    if (consecutiveZCsMsg == "warning" && !zcWarned && ctx.diag) {
                        SimDiagnostic w;
                        w.code = "consecutiveZeroCrossings";
                        w.message = msg;
                        w.time = ctx.tStart + ar.t;
                        ctx.diag->warn(w);
                        zcWarned = true;
                    }
                    zcRun = 0;
                    zcSuppressed = true;
                }
            }
            if (ar.status == AdvanceStatus::RootFound) {
                // Reinit a hair PAST the root: an element whose equation flips at
                // the surface (ideal switch) is still in its old mode exactly at
                // the root, and a reinit there would re-solve the old topology.
                const double rootBack = 1.0e-9 * std::max(1.0, std::fabs(ar.t));
                const double tRoot = ar.t + rootBack;
                // Event-reacting blocks (FMI Model Exchange) may reset the
                // continuous state: OUTPUT+ALGEBRAIC just PAST the crossing so
                // their inputs are current (a mode-held switch re-latches from the
                // post-crossing control, unambiguous where the surface sits
                // exactly on the threshold), then EVENT writes back into xvec.
                if (!eventIdx.empty()) {
                    ctx.t = ctx.tStart + tRoot;
                    ctx.x = xvec.data();
                    ctx.xdot = xdotvec.data();
                    ctx.nx = nx;
                    ctx.sideEffectFree = false; // committed pass, state may change
                    std::fill(outputs.begin(), outputs.end(), 0.0);
                    for (int i : outputIdx) {
                        auto fn = reg.getHandler(blocks[i].type);
                        if (fn) {
                            fn(ctx, blocks[i], Phase::OUTPUT);
                        }
                    }
                    resolveLabelSources();
                    if (!solveAlgebraicSystem()) {
                        algLoopFailed = true;
                        algLoopTime = ar.t;
                    }
                    for (int i : eventIdx) {
                        auto fn = reg.getHandler(blocks[i].type);
                        if (fn) {
                            fn(ctx, blocks[i], Phase::EVENT);
                        }
                    }
                }
                SimDiagnostic rdiag;
                if (!backend->reinit(tRoot, xvec.data(), rdiag)) {
                    return buildOutputJson("error",
                        "solver reinit failed at t=" + doubleToStr(tRoot) + ": " + rdiag.message,
                        time, blocks, blockState, inputIds, "");
                }
                backend->consistentInitialState(xvec.data());
                tReached = tRoot;
                zcLastRestart = tRoot;
            } else {
                break; // reached tout
            }
        }
        if (zcSuppressed) {
            // Resume root location: restart so the surfaces are re-evaluated.
            zcSuppressed = false;
            zcLastRestart = -1.0;
            SimDiagnostic zdiag;
            if (!backend->reinit(tReached, xvec.data(), zdiag)) {
                return buildOutputJson("error",
                    "solver reinit failed at t=" + doubleToStr(tReached) + ": " + zdiag.message,
                    time, blocks, blockState, inputIds, "");
            }
            backend->consistentInitialState(xvec.data());
        }
        return std::nullopt;
    };

    for (int step = 1; step <= samples; ++step) {
        if (c.isPaused) {
            auto pauseBegin = std::chrono::steady_clock::now();
            while (c.isPaused && c.isPaused()) {
                if (isCancelled && isCancelled()) {
                    return cancelledResult();
                }
                c.applySimEvents();
                std::this_thread::sleep_for(std::chrono::milliseconds(5));
            }
            c.pauseOffset += std::chrono::steady_clock::now() - pauseBegin;
        }
        c.applySimEvents();
        if (c.useRealTime) {
            const auto deadline = c.simWallStart
                + std::chrono::duration_cast<std::chrono::steady_clock::duration>(
                    std::chrono::duration<double>(step * dt))
                + c.pauseOffset;
            while (std::chrono::steady_clock::now() < deadline) {
                if (isCancelled && isCancelled()) {
                    return cancelledResult();
                }
                c.applySimEvents();
                // Keep the time indicator moving during a long inter-sample wait:
                // progress-only frames at the wall-clock simulated time.
                if (c.onProgress && c.progress) {
                    const double tEndAll = samples * dt;
                    double wallSimTime = std::chrono::duration<double>(
                        std::chrono::steady_clock::now() - c.simWallStart - c.pauseOffset)
                                             .count();
                    wallSimTime = std::min(wallSimTime, step * dt);
                    wallSimTime = std::max(wallSimTime, (step - 1) * dt);
                    const double prog = (tEndAll > 0.0) ? wallSimTime / tEndAll : 1.0;
                    publishSimProgress(*c.progress, c.onProgress, prog, ctx.tStart + wallSimTime,
                        time, blocks, blockState, inputIds, false);
                }
                std::this_thread::sleep_for(std::chrono::milliseconds(5));
            }
        }
        const double tout = step * dt;
        ctx.stepIndex = step; // major-step index (stable across this step)
        {
            // Extra output points of this interval (OutputOption): exact major
            // steps of the solver that only record; the discrete updates stay on
            // the base-step grid. They belong to the previous major step.
            const double tPrevGrid = (step - 1) * dt;
            for (double te : extraOutputTimes(tPrevGrid, tout)) {
                ctx.stepIndex = step - 1;
                if (auto stopped = advanceUntil(te)) {
                    return stopped;
                }
                if (algLoopFailed) {
                    break;
                }
                recordAt(te, true);
                time.push_back(ctx.tStart + te);
            }
            ctx.stepIndex = step;
        }
        if (!algLoopFailed) {
            if (auto stopped = advanceUntil(tout)) {
                return stopped;
            }
        }
        if (algLoopFailed) {
            break; // stop the output loop; the diagnostic is built below
        }
        if (zcDisabled) {
            // A crossing detected at this major step (not located): the event
            // fires at the step, as at a located root, then the solver restarts.
            majorStepRoots(tout, xvec.data(), gMajorNow.data());
            if (majorStepCrossed() && !eventIdx.empty()) {
                ctx.t = ctx.tStart + tout;
                ctx.x = xvec.data();
                ctx.xdot = xdotvec.data();
                ctx.nx = nx;
                ctx.sideEffectFree = false; // committed pass, state may change
                std::fill(outputs.begin(), outputs.end(), 0.0);
                for (int i : outputIdx) {
                    auto fn = reg.getHandler(blocks[i].type);
                    if (fn) {
                        fn(ctx, blocks[i], Phase::OUTPUT);
                    }
                }
                resolveLabelSources();
                if (!solveAlgebraicSystem()) {
                    algLoopFailed = true;
                    algLoopTime = tout;
                }
                for (int i : eventIdx) {
                    auto fn = reg.getHandler(blocks[i].type);
                    if (fn) {
                        fn(ctx, blocks[i], Phase::EVENT);
                    }
                }
                SimDiagnostic rdiag;
                if (!backend->reinit(tout, xvec.data(), rdiag)) {
                    return buildOutputJson("error",
                        "solver reinit failed at t=" + doubleToStr(tout) + ": " + rdiag.message,
                        time, blocks, blockState, inputIds, "");
                }
                backend->consistentInitialState(xvec.data());
                majorStepRoots(tout, xvec.data(), gMajorNow.data());
            }
            gMajorPrev = gMajorNow;
        }
        const bool recordGrid = isOutputGridPoint(tout);
        recordAt(tout, recordGrid);
        runDiscreteUpdate(tout);
        if (reinitDiscreteDae && step < samples) {
            SimDiagnostic rdiag;
            if (backend->reinit(tout, xvec.data(), rdiag)) {
                backend->consistentInitialState(xvec.data());
            }
        }
        if (recordGrid) {
            time.push_back(ctx.tStart + tout);
        }
        if (c.onProgress && c.progress) {
            const double progress = samples > 0 ? static_cast<double>(step) / samples : 1.0;
            publishSimProgress(*c.progress, c.onProgress, progress, ctx.tStart + tout, time, blocks,
                blockState, inputIds, false);
        }
        if (ctx.stopRequested) {
            break; // an FMU requested a clean early stop; keep results so far
        }
        if (isCancelled && isCancelled()) {
            return cancelledResult();
        }
    }
    // Leave the global-state pointers cleared for the result phase.
    ctx.x = nullptr;
    ctx.xdot = nullptr;
    ctx.g = nullptr;
    ctx.nx = 0;

    return std::nullopt;
}
//=============================================================================
} // namespace Nelson::NFlow
//=============================================================================
