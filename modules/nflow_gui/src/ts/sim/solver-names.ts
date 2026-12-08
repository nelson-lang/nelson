//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
// Solver names accepted by a model's "solver" field: the EXACT mirror of the
// engine table (nflow_engine/src/include/NFlowSolverNames.hpp), checked by
// solver-names.spec.ts against the C++ source. Each accepted name maps to the
// NFlow solver that runs it (its canonical name). A de facto standard name
// either names the same method (ode1..ode5, ode23, ode45, FixedStepDiscrete)
// or is substituted by the closest implemented one; the engine then reports a
// 'solverSubstituted' warning. The solver type is the type of the requested
// name, as the de facto standard defines it.
//=============================================================================
export interface SolverNameEntry {
  /** Accepted spelling (case-sensitive). */
  name: string;
  /** NFlow solver that runs it. */
  canonical: string;
  /** SolverType of the requested name. */
  fixedStep: boolean;
  /** The canonical method differs from the requested one. */
  substituted: boolean;
}
//=============================================================================
export const SOLVER_NAME_TABLE: readonly SolverNameEntry[] = [
  // NFlow names. '' (absent) and 'auto' select the default fixed-step loop.
  { name: '', canonical: '', fixedStep: true, substituted: false },
  { name: 'auto', canonical: 'auto', fixedStep: true, substituted: false },
  { name: 'discrete', canonical: 'discrete', fixedStep: true, substituted: false },
  { name: 'ode1', canonical: 'ode1', fixedStep: true, substituted: false },
  { name: 'ode2', canonical: 'ode2', fixedStep: true, substituted: false },
  { name: 'ode3', canonical: 'ode3', fixedStep: true, substituted: false },
  { name: 'ode4', canonical: 'ode4', fixedStep: true, substituted: false },
  { name: 'ode5', canonical: 'ode5', fixedStep: true, substituted: false },
  { name: 'ode23', canonical: 'ode23', fixedStep: false, substituted: false },
  { name: 'ode45', canonical: 'ode45', fixedStep: false, substituted: false },
  { name: 'variableStiff', canonical: 'variableStiff', fixedStep: false, substituted: false },
  { name: 'variableNonstiff', canonical: 'variableNonstiff', fixedStep: false, substituted: false },
  { name: 'cvodesBdf', canonical: 'cvodesBdf', fixedStep: false, substituted: false },
  { name: 'cvodesAdams', canonical: 'cvodesAdams', fixedStep: false, substituted: false },
  { name: 'dae', canonical: 'dae', fixedStep: false, substituted: false },
  { name: 'idas', canonical: 'idas', fixedStep: false, substituted: false },
  // De facto standard names.
  { name: 'FixedStepDiscrete', canonical: 'discrete', fixedStep: true, substituted: false },
  { name: 'VariableStepDiscrete', canonical: 'discrete', fixedStep: false, substituted: true },
  { name: 'ode8', canonical: 'ode45', fixedStep: true, substituted: true },
  { name: 'ode14x', canonical: 'ode45', fixedStep: true, substituted: true },
  { name: 'ode113', canonical: 'cvodesAdams', fixedStep: false, substituted: true },
  { name: 'ode15s', canonical: 'cvodesBdf', fixedStep: false, substituted: true },
  { name: 'ode23s', canonical: 'cvodesBdf', fixedStep: false, substituted: true },
  { name: 'ode23tb', canonical: 'cvodesBdf', fixedStep: false, substituted: true },
  { name: 'ode23t', canonical: 'idas', fixedStep: false, substituted: true },
  { name: 'daessc', canonical: 'idas', fixedStep: false, substituted: true },
];
//=============================================================================
export interface SolverNameInfo {
  known: boolean;
  requested: string;
  /** '' when unknown. */
  canonical: string;
  fixedStep: boolean;
  substituted: boolean;
}
//=============================================================================
export function resolveSolverName(name: string): SolverNameInfo {
  const entry = SOLVER_NAME_TABLE.find((e) => e.name === name);
  if (!entry) {
    return { known: false, requested: name, canonical: '', fixedStep: true, substituted: false };
  }
  return {
    known: true,
    requested: name,
    canonical: entry.canonical,
    fixedStep: entry.fixedStep,
    substituted: entry.substituted,
  };
}
//=============================================================================
/** The NFlow solver that runs `name`; an unknown name is returned unchanged. */
export function normalizeSolverName(name: string): string {
  const info = resolveSolverName(name);
  return info.known ? info.canonical : name;
}
//=============================================================================
export function isKnownSolverName(name: string): boolean {
  return resolveSolverName(name).known;
}
//=============================================================================
// Canonical-name predicates (apply them to normalizeSolverName's result).
export function isNativeFixedStepSolver(canonical: string): boolean {
  return ['ode1', 'ode2', 'ode3', 'ode4', 'ode5'].includes(canonical);
}
export function isNativeVariableStepSolver(canonical: string): boolean {
  return canonical === 'ode23' || canonical === 'ode45';
}
export function isCvodesSolver(canonical: string): boolean {
  return ['variableStiff', 'variableNonstiff', 'cvodesBdf', 'cvodesAdams'].includes(canonical);
}
export function isDaeSolver(canonical: string): boolean {
  return canonical === 'dae' || canonical === 'idas';
}
//=============================================================================
/**
 * True when the solver that runs `name` reads the variable-step settings
 * (RelTol, AbsTol, MaxStep, MinStep, InitialStep).
 */
export function solverUsesTolerances(name: string | undefined): boolean {
  if (typeof name !== 'string') return false;
  const canonical = normalizeSolverName(name);
  return (
    isNativeVariableStepSolver(canonical) || isCvodesSolver(canonical) || isDaeSolver(canonical)
  );
}
//=============================================================================
/** 'Fixed-step' or 'Variable-step' (an unknown name runs the fixed-step loop). */
export function solverTypeName(name: string): 'Fixed-step' | 'Variable-step' {
  const info = resolveSolverName(name);
  return !info.known || info.fixedStep ? 'Fixed-step' : 'Variable-step';
}
//=============================================================================
/**
 * Variable-step settings the editor keeps as extra root fields (round-tripped
 * on save) and forwards to a run: MinStep, InitialStep, ZeroCrossControl.
 */
export const SOLVER_EXTRA_ROOT_KEYS = ['minStep', 'initialStep', 'zeroCrossControl'] as const;
export const ZERO_CROSS_CONTROL_VALUES = ['UseLocalSettings', 'EnableAll', 'DisableAll'] as const;
//=============================================================================
