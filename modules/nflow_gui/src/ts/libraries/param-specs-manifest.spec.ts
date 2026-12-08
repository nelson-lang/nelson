//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
// The parameter kinds of the library manifests (paramSpecs) are consistent
// with the default values: every block declares them, a choice holds its
// default value, a text default is text, a boolean default is true or false,
// an expression default is a number, an array or a text.
//=============================================================================
import { existsSync, readdirSync, readFileSync } from 'node:fs';
import { join } from 'node:path';
import { expect, test } from 'vitest';
//=============================================================================
const moduleRoot = existsSync(join(process.cwd(), 'src', 'ts', 'libraries'))
  ? process.cwd()
  : join(process.cwd(), 'modules', 'nflow_gui');
const librariesRoot = join(moduleRoot, '..', 'nflow_blocks', 'libraries');
//=============================================================================
type Spec = { kind?: string; values?: unknown; caseInsensitive?: boolean; allowNumber?: boolean };
type ManifestBlock = {
  type: string;
  defaultParams?: Record<string, unknown> | null;
  paramSpecs?: Record<string, Spec>;
};
//=============================================================================
function manifestBlocks(): Array<{ library: string; block: ManifestBlock }> {
  return readdirSync(librariesRoot, { withFileTypes: true })
    .filter((entry) => entry.isDirectory())
    .map((entry) => join(librariesRoot, entry.name, 'library.json'))
    .filter((path) => existsSync(path))
    .flatMap((path) => {
      const manifest = JSON.parse(readFileSync(path, 'utf8')) as { blocks?: ManifestBlock[] };
      return (manifest.blocks || []).map((block) => ({ library: path, block }));
    });
}
//=============================================================================
function specProblem(spec: Spec, value: unknown): string {
  switch (spec.kind) {
    case 'enum': {
      if (!Array.isArray(spec.values) || spec.values.length === 0) return 'enum without values';
      if (!spec.values.every((v) => typeof v === 'string')) return 'enum values are not text';
      if (new Set(spec.values).size !== spec.values.length) return 'duplicated enum values';
      if (value === undefined) return '';
      if (typeof value !== 'string') return `default ${JSON.stringify(value)} is not text`;
      const values = spec.caseInsensitive
        ? (spec.values as string[]).map((v) => v.toLowerCase())
        : (spec.values as string[]);
      const wanted = spec.caseInsensitive ? value.toLowerCase() : value;
      return values.includes(wanted) ? '' : `default '${value}' is not one of the values`;
    }
    case 'string':
      if (value === undefined || typeof value === 'string') return '';
      if (spec.allowNumber && typeof value === 'number') return '';
      return `default ${JSON.stringify(value)} is not text`;
    case 'boolean':
      return value === undefined || typeof value === 'boolean'
        ? ''
        : `default ${JSON.stringify(value)} is not true or false`;
    case 'expression':
      return value !== null && typeof value === 'object' && !Array.isArray(value)
        ? 'default is an object'
        : '';
    default:
      return `unknown kind '${String(spec.kind)}'`;
  }
}
//=============================================================================
test('every block of the library manifests declares paramSpecs', () => {
  const missing = manifestBlocks()
    .filter(({ block }) => !block.paramSpecs || typeof block.paramSpecs !== 'object')
    .map(({ block }) => block.type);
  expect(missing).toEqual([]);
});
//=============================================================================
test('paramSpecs agree with the default values of the manifests', () => {
  const problems: string[] = [];
  for (const { block } of manifestBlocks()) {
    const defaults = block.defaultParams || {};
    for (const [name, spec] of Object.entries(block.paramSpecs || {})) {
      const problem = specProblem(spec, defaults[name]);
      if (problem) problems.push(`${block.type}.${name}: ${problem}`);
    }
  }
  expect(problems).toEqual([]);
});
//=============================================================================
