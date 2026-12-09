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
#include <string>
#include <cstddef>
#include <cstdlib>
//=============================================================================
// Solver names accepted by a model's "solver" field (and set_param 'Solver').
//
// One table, mirrored EXACTLY by the editor (nflow_gui/src/ts/sim/solver-names.ts,
// checked by a shared-table test). Each accepted name maps to the NFlow solver
// that runs it (its canonical name):
//   - the NFlow names name their own implementation;
//   - the de facto standard names either name the same method (ode1..ode5,
//     ode8, ode1be, ode23, ode45, ode23s, ode23t, ode23tb, FixedStepDiscrete)
//     or are SUBSTITUTED by the closest
//     implemented method; a substitution is never silent: the simulation and
//     the code generation report a 'solverSubstituted' warning.
// The solver type (Fixed-step / Variable-step) is the type of the requested
// name, as the de facto standard defines it (get_param 'SolverType').
//=============================================================================
namespace Nelson {
//=============================================================================
namespace NFlow {
    //=============================================================================
    struct SolverNameEntry
    {
        const char* name; // accepted spelling (case-sensitive)
        const char* canonical; // NFlow solver that runs it
        bool fixedStep; // SolverType of the requested name
        bool substituted; // the canonical method differs from the requested one
    };
    //=============================================================================
    inline const SolverNameEntry*
    solverNameTable(size_t& count)
    {
        static const SolverNameEntry table[] = {
            // NFlow names. "" (absent) and "auto" select the default fixed-step loop.
            { "", "", true, false },
            { "auto", "auto", true, false },
            { "discrete", "discrete", true, false },
            { "ode1", "ode1", true, false },
            { "ode2", "ode2", true, false },
            { "ode3", "ode3", true, false },
            { "ode4", "ode4", true, false },
            { "ode5", "ode5", true, false },
            { "ode23", "ode23", false, false },
            { "ode45", "ode45", false, false },
            { "variableStiff", "variableStiff", false, false },
            { "variableNonstiff", "variableNonstiff", false, false },
            { "cvodesBdf", "cvodesBdf", false, false },
            { "cvodesAdams", "cvodesAdams", false, false },
            { "dae", "dae", false, false },
            { "idas", "idas", false, false },
            // De facto standard names.
            { "FixedStepDiscrete", "discrete", true, false },
            { "VariableStepDiscrete", "VariableStepDiscrete", false, false },
            { "ode8", "ode8", true, false },
            { "ode1be", "ode1be", true, false },
            { "ode14x", "ode1be", true, true },
            { "ode113", "cvodesAdams", false, true },
            { "ode15s", "cvodesBdf", false, true },
            { "ode23s", "ode23s", false, false },
            { "ode23tb", "ode23tb", false, false },
            { "ode23t", "ode23t", false, false },
            { "daessc", "idas", false, true },
        };
        count = sizeof(table) / sizeof(table[0]);
        return table;
    }
    //=============================================================================
    struct SolverNameInfo
    {
        bool known = false;
        std::string requested; // the name as written
        std::string canonical; // the NFlow solver that runs it ("" when unknown)
        bool fixedStep = true;
        bool substituted = false;
    };
    //=============================================================================
    inline SolverNameInfo
    resolveSolverName(const std::string& name)
    {
        SolverNameInfo info;
        info.requested = name;
        size_t n = 0;
        const SolverNameEntry* table = solverNameTable(n);
        for (size_t k = 0; k < n; ++k) {
            if (name == table[k].name) {
                info.known = true;
                info.canonical = table[k].canonical;
                info.fixedStep = table[k].fixedStep;
                info.substituted = table[k].substituted;
                break;
            }
        }
        return info;
    }
    //=============================================================================
    // The NFlow solver that runs `name`; an unknown name is returned unchanged
    // (the caller reports it, see isKnownSolverName).
    inline std::string
    normalizeSolverName(const std::string& name)
    {
        const SolverNameInfo info = resolveSolverName(name);
        return info.known ? info.canonical : name;
    }
    //=============================================================================
    inline bool
    isKnownSolverName(const std::string& name)
    {
        return resolveSolverName(name).known;
    }
    //=============================================================================
    // Canonical-name predicates (apply them to normalizeSolverName's result).
    // Native fixed-step steppers (FixedStepBackend): the explicit Runge-Kutta
    // ode1 to ode5 and ode8, and the implicit backward Euler ode1be.
    inline bool
    isNativeFixedStepSolver(const std::string& canonical)
    {
        return canonical == "ode1" || canonical == "ode2" || canonical == "ode3"
            || canonical == "ode4" || canonical == "ode5" || canonical == "ode8"
            || canonical == "ode1be";
    }
    // Native variable-step steppers with error control: the explicit ode23 and
    // ode45, and the implicit one-step ode23s, ode23t and ode23tb.
    inline bool
    isNativeVariableStepSolver(const std::string& canonical)
    {
        return canonical == "ode23" || canonical == "ode45" || canonical == "ode23s"
            || canonical == "ode23t" || canonical == "ode23tb";
    }
    // The native solvers, for diagnostics that suggest one.
    inline const char*
    nativeSolverNamesText()
    {
        return "'ode1' to 'ode5', 'ode8', 'ode1be', 'ode23', 'ode45', 'ode23s', 'ode23t', "
               "'ode23tb'";
    }
    // Variable-step ODE backends provided by the ode_solvers module (CVODES).
    inline bool
    isCvodesSolver(const std::string& canonical)
    {
        return canonical == "variableStiff" || canonical == "variableNonstiff"
            || canonical == "cvodesBdf" || canonical == "cvodesAdams";
    }
    // Differential-algebraic backend (IDAS).
    inline bool
    isDaeSolver(const std::string& canonical)
    {
        return canonical == "dae" || canonical == "idas";
    }
    // Solvers integrated by the RHS-based solver loop (every solver but the
    // default fixed-step loop: "", "auto", "discrete").
    inline bool
    usesSolverLoop(const std::string& canonical)
    {
        return isNativeFixedStepSolver(canonical) || isNativeVariableStepSolver(canonical)
            || isCvodesSolver(canonical) || isDaeSolver(canonical);
    }
    //=============================================================================
    inline const char*
    solverTypeName(bool fixedStep)
    {
        return fixedStep ? "Fixed-step" : "Variable-step";
    }
    //=============================================================================
    // Short description of a canonical solver, for the substitution message.
    inline std::string
    solverMethodDescription(const std::string& canonical)
    {
        if (canonical == "discrete") {
            return "the fixed-step discrete solver";
        }
        if (canonical == "ode45") {
            return "the variable-step Dormand-Prince 5(4) method";
        }
        if (canonical == "ode1be") {
            return "the fixed-step implicit backward Euler method";
        }
        if (canonical == "cvodesAdams") {
            return "the variable-step Adams-Moulton method of CVODES";
        }
        if (canonical == "cvodesBdf") {
            return "the variable-step BDF method of CVODES";
        }
        if (canonical == "idas") {
            return "the variable-step DAE solver IDAS";
        }
        return "'" + canonical + "'";
    }
    //=============================================================================
    // Text of the 'solverSubstituted' diagnostic ("" when nothing is substituted).
    inline std::string
    solverSubstitutionMessage(const SolverNameInfo& info)
    {
        if (!info.known || !info.substituted) {
            return std::string();
        }
        return "the solver '" + info.requested + "' is not implemented; it runs as '"
            + info.canonical + "' (" + solverMethodDescription(info.canonical) + ")";
    }
    //=============================================================================
    // Every accepted name, comma-separated (for the unknown-solver error).
    inline std::string
    acceptedSolverNamesText()
    {
        size_t n = 0;
        const SolverNameEntry* table = solverNameTable(n);
        std::string text;
        for (size_t k = 0; k < n; ++k) {
            if (table[k].name[0] == '\0') {
                continue;
            }
            if (!text.empty()) {
                text += ", ";
            }
            text += table[k].name;
        }
        return text;
    }
    //=============================================================================
    // Development flag NFLOW_STANDARD_SOLVER_DEFAULTS=1: variable-step defaults
    // of the de facto standard (RelTol 1e-3, MaxStep = span / 50). Off by
    // default until the switch; removed with it.
    inline bool
    standardSolverDefaultsEnabled()
    {
#ifdef _MSC_VER
        char* v = nullptr;
        size_t len = 0;
        if (_dupenv_s(&v, &len, "NFLOW_STANDARD_SOLVER_DEFAULTS") != 0 || v == nullptr) {
            return false;
        }
        const bool on = (v[0] == '1');
        free(v);
        return on;
#else
        const char* v = std::getenv("NFLOW_STANDARD_SOLVER_DEFAULTS");
        return v != nullptr && v[0] == '1';
#endif
    }
    //=============================================================================
    // Accepted values of the model's "zeroCrossControl" field (ZeroCrossControl).
    inline bool
    isZeroCrossControlValue(const std::string& value)
    {
        return value == "UseLocalSettings" || value == "EnableAll" || value == "DisableAll";
    }
    //=============================================================================
} // namespace NFlow
//=============================================================================
} // namespace Nelson
//=============================================================================
