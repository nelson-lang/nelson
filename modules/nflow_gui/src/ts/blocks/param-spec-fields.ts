//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
// Inspector fields derived from the parameter kinds a library manifest
// declares (paramSpecs): an enum parameter is a list of its values, a boolean
// parameter a checkbox, the other kinds are text fields. Used for the blocks no dedicated panel handles.
//=============================================================================
import type { Block } from './inspector.js';
import type { BlockPanelDeps } from './inspector-block.js';
import type { FieldDef } from './inspector-utils.js';
import type { ParamSpec } from '../libraries/block-descriptor.js';
import { blockTemplates } from '../render/block/templates.js';
import { renderGenericFieldsPanel } from './components/inspector-fields.js';
//=============================================================================
export function paramSpecsOf(type: string): Record<string, ParamSpec> | null {
  const template = (blockTemplates as Record<string, { paramSpecs?: unknown }>)[type];
  const specs = template?.paramSpecs;
  if (!specs || typeof specs !== 'object') return null;
  return specs as Record<string, ParamSpec>;
}
//=============================================================================
export function fieldsFromParamSpecs(
  specs: Record<string, ParamSpec>,
  params: Record<string, unknown> = {}
): FieldDef[] {
  const fields: FieldDef[] = [];
  for (const [key, spec] of Object.entries(specs)) {
    if (!spec || typeof spec !== 'object') continue;
    if (spec.kind === 'enum' && Array.isArray(spec.values)) {
      const values = spec.values.map(String);
      // A value the list does not hold (an old file) stays visible and selected.
      const current = params[key];
      if (typeof current === 'string' && current !== '' && !values.includes(current)) {
        values.unshift(current);
      }
      fields.push({
        key,
        label: key,
        inputType: 'select',
        options: values.map((value) => ({ value, label: value })),
        event: 'change',
        callUpdate: true,
      });
    } else if (spec.kind === 'boolean') {
      fields.push({ key, label: key, inputType: 'checkbox', event: 'change', callUpdate: true });
    } else if (spec.kind === 'expression' || spec.kind === 'string') {
      // Committed on change, like the generated panels: a parameter can set the
      // ports or the icon text, and the block is redrawn once per edit.
      fields.push({ key, label: key, inputType: 'text', event: 'change', callUpdate: true });
    }
  }
  return fields;
}
//=============================================================================
export function renderFromParamSpecs(block: Block, deps: BlockPanelDeps): boolean {
  const specs = paramSpecsOf(String(block.type ?? ''));
  if (!specs) return false;
  const fields = fieldsFromParamSpecs(specs, (block.params || {}) as Record<string, unknown>);
  if (fields.length === 0) return false;
  renderGenericFieldsPanel(deps.inspectorBody, block, deps, fields);
  return true;
}
//=============================================================================
