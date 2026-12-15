//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import { expect, test } from '@playwright/test';
import { readFileSync } from 'node:fs';
import { dirname, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';

const fixtures = resolve(
  dirname(fileURLToPath(import.meta.url)),
  '../../../../../../interpreter/tests/ast_contract'
);
const readFixture = (name: string) => readFileSync(resolve(fixtures, name + '.json'), 'utf8');

test('reads public Nelson exports in a browser', async ({ page }) => {
  const exports = [
    'function_continuation',
    'class_signatures',
    'signature_native',
    'resolution_native',
    'dependencies_reference',
  ].map(readFixture);
  const result = await page.evaluate((documents) => {
    const [functionText, classText, signatureText, resolutionText, dependenciesText] = documents;
    const fn = JSON.parse(functionText);
    const cls = JSON.parse(classText);
    const signature = JSON.parse(signatureText);
    const resolution = JSON.parse(resolutionText);
    const dependencies = JSON.parse(dependenciesText);
    const argument = fn.root.children[0].signature.inputs[0];
    const methodArgument = cls.root.children[0].children[0].signature.inputs[0];
    const localArgument = cls.root.children[1].signature.inputs[0];
    return {
      version: fn.schemaVersion,
      complete: fn.complete && cls.complete,
      argument: [
        argument.name,
        argument.span.precision,
        argument.span.startLine,
        argument.span.endLine,
      ],
      methodLine: methodArgument.span.startLine,
      localLine: localArgument.span.startLine,
      coverage: signature.Coverage,
      resolution: resolution.Status,
      dependency: [dependencies[0].Name, dependencies[0].Status],
    };
  }, exports);
  expect(result).toEqual({
    version: '1.4.0',
    complete: true,
    argument: ['x', 'exact', 3, 4],
    methodLine: 5,
    localLine: 13,
    coverage: 'partial',
    resolution: 'resolved',
    dependency: ['sum', 'resolved'],
  });
});
