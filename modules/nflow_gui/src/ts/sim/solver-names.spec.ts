//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import { readFileSync } from 'node:fs';
import path from 'node:path';
import {
  SOLVER_NAME_TABLE,
  isKnownSolverName,
  normalizeSolverName,
  resolveSolverName,
  solverTypeName,
  solverUsesTolerances,
} from './solver-names.js';
//=============================================================================
const cwd = path.resolve(process.cwd());
const moduleDir = path.basename(cwd) === 'nflow_gui' ? cwd : path.join(cwd, 'modules', 'nflow_gui');
const repoDir = path.resolve(moduleDir, '..', '..');
//=============================================================================
// The engine table, parsed from its single C++ source.
function engineTable(): Array<{
  name: string;
  canonical: string;
  fixedStep: boolean;
  substituted: boolean;
}> {
  const header = readFileSync(
    path.join(repoDir, 'modules/nflow_engine/src/include/NFlowSolverNames.hpp'),
    'utf8'
  );
  const body = header.slice(
    header.indexOf('static const SolverNameEntry table[]'),
    header.indexOf('count = sizeof(table)')
  );
  const rows = [
    ...body.matchAll(/\{\s*"([^"]*)",\s*"([^"]*)",\s*(true|false),\s*(true|false)\s*\}/g),
  ];
  return rows.map((m) => ({
    name: m[1],
    canonical: m[2],
    fixedStep: m[3] === 'true',
    substituted: m[4] === 'true',
  }));
}
//=============================================================================
describe('solver names: TS mirror of the engine table', () => {
  test('the TS table equals the C++ table, row by row', () => {
    const cpp = engineTable();
    expect(cpp.length).toBeGreaterThan(20);
    expect(SOLVER_NAME_TABLE.map((e) => ({ ...e }))).toEqual(cpp);
  });

  test('the de facto standard names are accepted and normalized', () => {
    const expected: Record<string, string> = {
      FixedStepDiscrete: 'discrete',
      VariableStepDiscrete: 'VariableStepDiscrete',
      ode1: 'ode1',
      ode2: 'ode2',
      ode3: 'ode3',
      ode4: 'ode4',
      ode5: 'ode5',
      ode8: 'ode8',
      ode1be: 'ode1be',
      ode14x: 'ode1be',
      ode45: 'ode45',
      ode23: 'ode23',
      ode113: 'cvodesAdams',
      ode15s: 'cvodesBdf',
      ode23s: 'ode23s',
      ode23t: 'ode23t',
      ode23tb: 'ode23tb',
      daessc: 'idas',
    };
    for (const [name, canonical] of Object.entries(expected)) {
      expect(isKnownSolverName(name)).toBe(true);
      expect(normalizeSolverName(name)).toBe(canonical);
    }
  });

  test('the NFlow names keep naming their own implementation', () => {
    for (const name of [
      '',
      'auto',
      'discrete',
      'ode1',
      'ode4',
      'ode45',
      'variableStiff',
      'variableNonstiff',
      'cvodesBdf',
      'cvodesAdams',
      'dae',
      'idas',
    ]) {
      const info = resolveSolverName(name);
      expect(info.known).toBe(true);
      expect(info.canonical).toBe(name);
      expect(info.substituted).toBe(false);
    }
  });

  test('substitutions are flagged, same-method aliases are not', () => {
    for (const name of ['ode113', 'ode15s', 'daessc', 'ode14x']) {
      expect(resolveSolverName(name).substituted).toBe(true);
    }
    for (const name of ['ode8', 'ode1be', 'ode23s', 'ode23t', 'ode23tb', 'VariableStepDiscrete']) {
      expect(resolveSolverName(name).substituted).toBe(false);
    }
    expect(resolveSolverName('FixedStepDiscrete').substituted).toBe(false);
    expect(resolveSolverName('ode23').substituted).toBe(false);
  });

  test('an unknown name is kept and reported unknown (case-sensitive)', () => {
    expect(isKnownSolverName('odeUnknown')).toBe(false);
    expect(normalizeSolverName('odeUnknown')).toBe('odeUnknown');
    expect(isKnownSolverName('ODE45')).toBe(false);
  });

  test('solver type and tolerance visibility follow the table', () => {
    expect(solverTypeName('ode3')).toBe('Fixed-step');
    expect(solverTypeName('ode23')).toBe('Variable-step');
    expect(solverTypeName('ode15s')).toBe('Variable-step');
    expect(solverTypeName('')).toBe('Fixed-step');
    expect(solverUsesTolerances('ode23')).toBe(true);
    expect(solverUsesTolerances('ode15s')).toBe(true);
    expect(solverUsesTolerances('idas')).toBe(true);
    expect(solverUsesTolerances('ode8')).toBe(false); // a fixed-step method
    expect(solverUsesTolerances('ode1be')).toBe(false);
    expect(solverUsesTolerances('ode23s')).toBe(true);
    expect(solverUsesTolerances('ode23t')).toBe(true);
    expect(solverUsesTolerances('ode23tb')).toBe(true);
    expect(solverUsesTolerances('ode5')).toBe(false);
    expect(solverUsesTolerances('VariableStepDiscrete')).toBe(false); // no continuous state
    expect(solverUsesTolerances(undefined)).toBe(false);
  });

  test('the editor solver menu offers every accepted name', () => {
    const sidebar = readFileSync(
      path.join(moduleDir, 'src/ts/app/components/sidebar-panels.tsx'),
      'utf8'
    );
    const select = sidebar.slice(
      sidebar.indexOf('<select id="simSolver"'),
      sidebar.indexOf('</select>', sidebar.indexOf('<select id="simSolver"'))
    );
    const values = [...select.matchAll(/<option\s+value="([^"]*)"/g)].map((m) => m[1]);
    for (const entry of SOLVER_NAME_TABLE) {
      if (entry.name === '') continue;
      expect(values).toContain(entry.name);
    }
  });
});
//=============================================================================
