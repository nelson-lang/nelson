//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#pragma once
//=============================================================================
#include <functional>
#include <memory>
#include <string>
#include <vector>
#include "SimEngineTypes.hpp" // IBlockResource, SimDiagnostic
#include "nlsNflow_blocks_exports.h"
//=============================================================================
namespace Nelson {
//=============================================================================
namespace NFlow {
    //=============================================================================
    // Seam for embedding an FMI Co-Simulation component as an NFlow block.
    // nflow_blocks defines the interface; nflow_fmi implements it and registers
    // a factory at startup, so nflow_blocks has no FMI / fmi4c dependency.
    //
    // An IFmuComponent is owned by BlockState::external: the FMU instance (and
    // any temporary extraction directory) is released when the simulation ends,
    // fails, or is cancelled.
    //=============================================================================
    class IFmuComponent : public IBlockResource
    {
    public:
        // Instantiate and run initialization mode for [startTime, stopTime].
        // Named parameters (tunable start values of any numeric/boolean FMI type,
        // converted from double) are applied in initialization mode. Called once
        // from the block INIT phase.
        virtual bool
        initialize(double startTime, double stopTime,
            const std::vector<std::string>& parameterNames,
            const std::vector<double>& parameterValues, SimDiagnostic& diag)
            = 0;

        // Number of portable (numeric/boolean, double-backed) input / output
        // PORTS exposed by the FMU. One port per portable variable; an
        // array-valued FMI3 variable is a single port of width > 1.
        virtual int
        numInputs() const
            = 0;
        virtual int
        numOutputs() const
            = 0;

        // Element count (array size) of input / output port p; 1 for a scalar.
        virtual int
        inputPortWidth(int) const
        {
            return 1;
        }
        virtual int
        outputPortWidth(int) const
        {
            return 1;
        }

        virtual int
        totalInputElements() const
        {
            int t = 0;
            for (int p = 0; p < numInputs(); ++p) {
                t += inputPortWidth(p);
            }
            return t;
        }
        virtual int
        totalOutputElements() const
        {
            int t = 0;
            for (int p = 0; p < numOutputs(); ++p) {
                t += outputPortWidth(p);
            }
            return t;
        }

        // Set the inputs from a flat array of `n` elements spanning every input
        // port in declaration order (port p occupies inputPortWidth(p) slots).
        // Each value is converted to the variable's FMI type.
        virtual bool
        setInputs(const double* values, int n, SimDiagnostic& diag)
            = 0;

        // Copy the current outputs (converted to double) into a flat array of
        // `n` elements spanning every output port. Pure query of FMU state.
        virtual bool
        getOutputs(double* out, int n, SimDiagnostic& diag)
            = 0;

        virtual bool
        doStep(double currentTime, double stepSize, SimDiagnostic& diag)
            = 0;

        // Optional: the diagram's relative tolerance, set before initialize() and
        // passed to the FMU in enterInitializationMode. Ignored by default.
        virtual void
        setSolverTolerance(double relTol)
        {
            (void)relTol;
        }

        // Optional: coordinated initialization. When deferral is requested before
        // initialize(), initialize() leaves the FMU in initialization mode: the
        // host may then set inputs and read outputs to settle the initial values
        // of connected components, and finishInitialization() leaves the mode
        // (doStep / saveState finish it when the host did not). The defaults keep
        // the one-call initialization.
        virtual void
        setDeferredInitialization(bool defer)
        {
            (void)defer;
        }
        // Requests the FMI 3.0 Scheduled Execution interface (model partitions
        // activated by the host's clocks) instead of Co-Simulation. Called
        // before initialize(); an FMU without Co-Simulation uses it anyway.
        virtual void
        setScheduledExecution(bool scheduled)
        {
            (void)scheduled;
        }
        virtual bool
        inInitialization() const
        {
            return false;
        }
        virtual bool
        finishInitialization(SimDiagnostic&)
        {
            return true;
        }

        // Optional: exact 64-bit integer and text ports. The kind of port p is 0
        // for a double-backed port, 1 for Int64, 2 for UInt64 and 3 for a text
        // port (String variable, or Binary variable as hexadecimal text). The
        // I64 accessors move the `n` elements of an Int64/UInt64 port as long
        // long (a UInt64 value as its raw bit pattern), without the double
        // rounding beyond 2^53; the string accessors move a text port.
        virtual int
        inputPortExactKind(int) const
        {
            return 0;
        }
        virtual int
        outputPortExactKind(int) const
        {
            return 0;
        }
        virtual bool
        setInputI64(int port, const long long* values, int n, SimDiagnostic& diag)
        {
            (void)port;
            (void)values;
            (void)n;
            (void)diag;
            return false;
        }
        virtual bool
        getOutputI64(int port, long long* out, int n, SimDiagnostic& diag)
        {
            (void)port;
            (void)out;
            (void)n;
            (void)diag;
            return false;
        }
        virtual bool
        setInputString(int port, const std::vector<std::string>& values, SimDiagnostic& diag)
        {
            (void)port;
            (void)values;
            (void)diag;
            return false;
        }
        virtual bool
        getOutputString(int port, std::vector<std::string>& out, SimDiagnostic& diag)
        {
            (void)port;
            (void)out;
            (void)diag;
            return false;
        }

        // Optional: read any scalar numeric variable by name (converted to
        // double), and set a parameter by name. Used to propagate calculated
        // parameters between components during coordinated initialization.
        // The defaults report "unsupported".
        virtual bool
        getVariableByName(const std::string& name, double& value, SimDiagnostic& diag)
        {
            (void)name;
            (void)value;
            (void)diag;
            return false;
        }
        virtual bool
        setParameterByName(const std::string& name, double value, SimDiagnostic& diag)
        {
            (void)name;
            (void)value;
            (void)diag;
            return false;
        }

        // Optional: snapshot / rollback of the full FMU state, used by iterative
        // co-simulation coupling and step rejection. canSaveState() reports
        // canGetAndSetFMUState; restoreState() rolls back to the last saveState().
        // The defaults report "unsupported".
        virtual bool
        canSaveState() const
        {
            return false;
        }
        virtual bool
        saveState(SimDiagnostic&)
        {
            return false;
        }
        virtual bool
        restoreState(SimDiagnostic&)
        {
            return false;
        }

        // Optional: restrict and order the exposed ports to the diagram's declared
        // variable names, so they line up with the wired signals instead of every
        // FMU variable in modelDescription order. The default keeps all ports.
        // Called before initialize().
        virtual bool
        configurePorts(const std::vector<std::string>& inputNames,
            const std::vector<std::string>& outputNames, SimDiagnostic& diag)
        {
            (void)inputNames;
            (void)outputNames;
            (void)diag;
            return true;
        }
    };
    //=============================================================================
    // Factory: takes an FMU path (a .fmu archive or an extracted directory) and
    // returns a component ready to initialize, or nullptr with a diagnostic.
    //=============================================================================
    using FmuComponentFactory
        = std::function<std::unique_ptr<IFmuComponent>(const std::string& fmuPath, SimDiagnostic&)>;
    NLSNFLOW_BLOCKS_IMPEXP void
    registerFmuComponentFactory(FmuComponentFactory factory);
    // True when nflow_fmi is loaded and has registered a factory.
    NLSNFLOW_BLOCKS_IMPEXP bool
    hasFmuComponentFactory();
    // Fills diag and returns nullptr when no factory is registered or the FMU
    // cannot be loaded.
    NLSNFLOW_BLOCKS_IMPEXP std::unique_ptr<IFmuComponent>
    makeFmuComponent(const std::string& fmuPath, SimDiagnostic& diag);
    //=============================================================================
    // Seam for embedding an FMI 3.0 Model Exchange component as an NFlow block.
    // The FMU exposes only the model equations (derivatives, outputs, event
    // indicators); the NFlow solver owns the integration. The block joins the
    // global continuous-state vector and its event indicators feed the shared
    // zero-crossing machinery.
    //
    // Lifecycle:
    //   initialize()   once, from the block INIT phase (instantiate, init, and
    //                  enter continuous-time mode; capture the initial states).
    //   setStateTime() + getOutputs()      per OUTPUT evaluation.
    //   setStateTime() + getDerivatives()  per DERIVATIVE evaluation (RHS).
    //   setStateTime() + getEventIndicators() per ZERO_CROSSING evaluation.
    //   handleEvent()  at a located crossing (enter event mode, update discrete
    //                  states, read back the reset continuous states).
    //=============================================================================
    class IFmuMeComponent : public IBlockResource
    {
    public:
        // Initialization mode, tunable parameters (as for Co-Simulation), then
        // continuous-time mode with the initial continuous states captured.
        // Called once from the block INIT phase.
        virtual bool
        initialize(double startTime, double stopTime,
            const std::vector<std::string>& parameterNames,
            const std::vector<double>& parameterValues, SimDiagnostic& diag)
            = 0;

        // Optional: the diagram's relative tolerance, set before initialize() and
        // passed to the FMU in enterInitializationMode. Ignored by default.
        virtual void
        setSolverTolerance(double relTol)
        {
            (void)relTol;
        }

        // Known after initialize().
        virtual int
        numContinuousStates() const
            = 0;
        virtual int
        numEventIndicators() const
            = 0;

        // Copies min(n, numContinuousStates()) initial states into x, to seed the
        // global x0.
        virtual void
        getInitialStates(double* x, int n) const
            = 0;

        // Port mapping, same semantics as IFmuComponent.
        virtual int
        numInputs() const
            = 0;
        virtual int
        numOutputs() const
            = 0;
        virtual int
        inputPortWidth(int) const
        {
            return 1;
        }
        virtual int
        outputPortWidth(int) const
        {
            return 1;
        }
        virtual int
        totalInputElements() const
        {
            int t = 0;
            for (int p = 0; p < numInputs(); ++p) {
                t += inputPortWidth(p);
            }
            return t;
        }
        virtual int
        totalOutputElements() const
        {
            int t = 0;
            for (int p = 0; p < numOutputs(); ++p) {
                t += outputPortWidth(p);
            }
            return t;
        }
        virtual bool
        setInputs(const double* values, int n, SimDiagnostic& diag)
            = 0;
        virtual bool
        getOutputs(double* out, int n, SimDiagnostic& diag)
            = 0;

        // setTime + setContinuousStates from the solver. Called before any get*.
        virtual bool
        setStateTime(double time, const double* x, int n, SimDiagnostic& diag)
            = 0;

        virtual bool
        getDerivatives(double* xdot, int n, SimDiagnostic& diag)
            = 0;

        virtual bool
        getEventIndicators(double* g, int n, SimDiagnostic& diag)
            = 0;

        // Processes a located state event: enter event mode, iterate the discrete
        // states to a fixed point, read back the continuous states if reset.
        // xin is the crossing state, xout the post-event state (n elements);
        // statesChanged reports a reset. Leaves the FMU in continuous-time mode.
        virtual bool
        handleEvent(
            const double* xin, double* xout, int n, bool& statesChanged, SimDiagnostic& diag)
            = 0;

        // FMI 3.0 clocks. The component appends one zero-crossing surface per
        // input clock after its event indicators (getEventIndicators then fills
        // numEventIndicators() + numClockSurfaces() values): a periodic clock
        // crosses zero just before its next tick, a triggered clock when its
        // input rises through 0.5. Surfaces are rising-only.
        virtual int
        numClockSurfaces() const
        {
            return 0;
        }

        // The major step being computed: an output clock reads 1 over the major
        // step it ticked in. Set before the outputs are read.
        virtual void
        setStepIndex(long long stepIndex)
        {
            (void)stepIndex;
        }

        // A committed pass at `time`, in major step `stepIndex`: the clocks that
        // are due (periodic tick reached, triggered input risen) tick in Event
        // Mode, with their clocked inputs written and their clocked outputs read.
        // `handled` reports that Event Mode was entered; when x is not null the
        // (possibly reset) continuous states are written back to it and
        // `statesChanged` reports a reset. Leaves the FMU in continuous-time mode.
        virtual bool
        processClocks(double time, long long stepIndex, double* x, int n, bool& handled,
            bool& statesChanged, SimDiagnostic& diag)
        {
            (void)time;
            (void)stepIndex;
            (void)x;
            (void)n;
            (void)diag;
            handled = false;
            statesChanged = false;
            return true;
        }
    };
    //=============================================================================
    using FmuMeComponentFactory = std::function<std::unique_ptr<IFmuMeComponent>(
        const std::string& fmuPath, SimDiagnostic&)>;
    NLSNFLOW_BLOCKS_IMPEXP void
    registerFmuMeComponentFactory(FmuMeComponentFactory factory);
    NLSNFLOW_BLOCKS_IMPEXP bool
    hasFmuMeComponentFactory();
    NLSNFLOW_BLOCKS_IMPEXP std::unique_ptr<IFmuMeComponent>
    makeFmuMeComponent(const std::string& fmuPath, SimDiagnostic& diag);
    //=============================================================================
} // namespace NFlow
//=============================================================================
} // namespace Nelson
//=============================================================================
