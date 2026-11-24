//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import type { NotebookCtx } from './context';
//=============================================================================
export type RunMode = 'all' | 'section' | 'reactive' | 'nothing';
export function runWithMode(ctx: NotebookCtx, mode: RunMode | undefined, blockId: string): void {
  if (mode === 'nothing') return;
  if (mode === 'reactive') void ctx.runReactive(blockId);
  else if (mode === 'section') void ctx.runSection(blockId);
  else void ctx.runAll();
}
//=============================================================================
/** The Nelson assignment a control contributes to the shared workspace. */
export function controlAssignment(block: { type: string; props: Record<string, unknown> }): string {
  const p = block.props as Record<string, string | number | boolean>;
  const name = String(p.varName ?? '').trim();
  if (!IDENTIFIER.test(name)) return '';
  switch (block.type) {
    case 'slider':
    case 'numberfield':
      return `${name} = ${formatNumber(p.value)}`;
    case 'checkbox':
      return `${name} = ${p.checked ? 'true' : 'false'}`;
    case 'statebutton':
      return `${name} = ${p.on ? 'true' : 'false'}`;
    case 'dropdown':
      return `${name} = ${formatScalarOrString(String(p.value ?? ''))}`;
    case 'textfield':
    case 'datepicker':
    case 'filebrowser':
      return `${name} = ${stringLiteral(String(p.value ?? ''))}`;
    case 'varselect': {
      // Alias the picked workspace variable, only when it is a plain identifier.
      const picked = String(p.value ?? '').trim();
      return IDENTIFIER.test(picked) ? `${name} = ${picked}` : '';
    }
    case 'rangeslider':
      return `${name} = [${formatNumber(p.low)} ${formatNumber(p.high)}]`;
    case 'colorpicker':
      return `${name} = ${hexToRgb(String(p.value))}`;
    default:
      return '';
  }
}
//=============================================================================
/** A control whose assignment reads another variable: it runs just before the cells below it. */
export function isAliasControl(type: string): boolean {
  return type === 'varselect';
}
//=============================================================================
/** Alias assignments above `index` not applied yet in this run; `applied` keeps their keys. */
export function pendingAliases(
  blocks: { id?: string; type: string; props: Record<string, unknown> }[],
  index: number,
  applied: Set<string>
): string[] {
  const out: string[] = [];
  for (let i = 0; i < Math.min(index, blocks.length); i++) {
    const b = blocks[i];
    const key = b.id ?? `#${i}`;
    if (!isAliasControl(b.type) || applied.has(key)) continue;
    applied.add(key);
    const a = controlAssignment(b);
    if (a) out.push(a);
  }
  return out;
}
//=============================================================================
const IDENTIFIER = /^[A-Za-z_][A-Za-z0-9_]*$/;
const NUMERIC_LITERAL = /^[+-]?(\d+\.?\d*|\.\d+)([eE][+-]?\d+)?$/;
//=============================================================================
function formatNumber(v: unknown): string {
  const n = Number(v);
  if (n === Infinity) return 'Inf';
  if (n === -Infinity) return '-Inf';
  return String(n);
}
//=============================================================================
function formatScalarOrString(v: string): string {
  const s = v.trim();
  return NUMERIC_LITERAL.test(s) ? formatNumber(s) : stringLiteral(v);
}
//=============================================================================
// A double-quoted literal: quotes are doubled, line breaks become newline calls.
function stringLiteral(v: string): string {
  const parts = v.split(/\r\n|\r|\n/).map((s) => `"${s.replace(/"/g, '""')}"`);
  return parts.join(' + newline + ');
}
//=============================================================================
function hexToRgb(hex: string): string {
  const m = /^#?([0-9a-f]{2})([0-9a-f]{2})([0-9a-f]{2})$/i.exec(hex);
  if (!m) return '[0 0 0]';
  const c = (i: number) => (parseInt(m[i], 16) / 255).toFixed(3);
  return `[${c(1)} ${c(2)} ${c(3)}]`;
}
//=============================================================================
