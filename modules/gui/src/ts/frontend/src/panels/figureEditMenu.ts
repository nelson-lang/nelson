//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import type { MenuNode } from '../rpc/types';
//=============================================================================
// The context menu of the plot edit mode: the engine lists the entries of the
// object under a right click (and selects it); an entry is an op the engine
// applies to the selection, or a value the page asks for first.
//=============================================================================
export type EditMenuOp =
  | { kind: 'edit'; value: 'cut' | 'copy' | 'paste' | 'delete' }
  | { kind: 'set'; values: Record<string, unknown> }
  | { kind: 'color'; property: string; value: string }
  | { kind: 'font'; value: EditMenuFont }
  | { kind: 'text'; value: string }
  | { kind: 'colormap' | 'legend' | 'clear' | 'inspect' | 'close'; value?: unknown };
export interface EditMenuFont {
  FontName: string;
  FontSize: number;
  FontWeight: string;
  FontAngle: string;
}
export interface EditMenuAnswer {
  items: MenuNode[];
  ops: EditMenuOp[];
}
// What choosing an entry does: a request to the engine, a value to ask for, or
// the figure to close.
export type EditMenuStep =
  | { kind: 'request'; request: Record<string, unknown> }
  | { kind: 'color'; property: string; value: string }
  | { kind: 'font'; value: EditMenuFont }
  | { kind: 'text'; value: string }
  | { kind: 'close' };
//=============================================================================
// The request for the menu under (clientX, clientY): the point in the pixels of
// the drawn figure, from the bottom left.
export function editMenuRequest(
  figure: { width: number; height: number },
  rect: { left: number; top: number; width: number; height: number },
  clientX: number,
  clientY: number
) {
  return {
    action: 'editmenu',
    x: ((clientX - rect.left) / rect.width) * figure.width,
    y: (1 - (clientY - rect.top) / rect.height) * figure.height,
  };
}
//=============================================================================
// The answer of the engine, its entries in the language of the page.
export function editMenuAnswer(
  result: unknown,
  translate: (text: string) => string
): EditMenuAnswer | null {
  const answer = result as Partial<EditMenuAnswer> | null;
  if (!answer || !Array.isArray(answer.items) || answer.items.length === 0) return null;
  const local = (items: MenuNode[]): MenuNode[] =>
    items.map((item) => ({
      ...item,
      text: translate(item.text),
      children: item.children ? local(item.children) : undefined,
    }));
  return { items: local(answer.items), ops: Array.isArray(answer.ops) ? answer.ops : [] };
}
//=============================================================================
// The step of the entry of handle `item` (its index in ops, from 1).
export function editMenuStep(answer: EditMenuAnswer, item: number): EditMenuStep | null {
  const op = answer.ops[item - 1];
  if (!op) return null;
  switch (op.kind) {
    case 'edit':
      return { kind: 'request', request: { action: 'edit', item: op.value } };
    case 'color':
      return { kind: 'color', property: op.property, value: op.value || '#000000' };
    case 'font':
      return { kind: 'font', value: op.value };
    case 'text':
      return { kind: 'text', value: op.value };
    case 'close':
      return { kind: 'close' };
    default:
      return { kind: 'request', request: editMenuSetRequest(op) };
  }
}
//=============================================================================
export function editMenuSetRequest(op: EditMenuOp | { kind: 'set'; values: object }) {
  return { action: 'edit', item: 'menuop', op };
}
//=============================================================================
// The request giving a color chosen in the page ("#rrggbb") to a property.
export function editMenuColorRequest(property: string, hex: string) {
  const value = /^#([0-9a-f]{6})$/i.exec(hex.trim());
  const rgb = value
    ? [0, 2, 4].map((k) => parseInt(value[1].slice(k, k + 2), 16) / 255)
    : [0, 0, 0];
  return editMenuSetRequest({ kind: 'set', values: { [property]: rgb } });
}
//=============================================================================
export function editMenuFontRequest(font: {
  family: string;
  size: number;
  bold: boolean;
  italic: boolean;
}) {
  return editMenuSetRequest({
    kind: 'set',
    values: {
      FontName: font.family,
      FontSize: font.size,
      FontWeight: font.bold ? 'bold' : 'normal',
      FontAngle: font.italic ? 'italic' : 'normal',
    },
  });
}
//=============================================================================
export function editMenuTextRequest(text: string) {
  return editMenuSetRequest({ kind: 'set', values: { String: text } });
}
//=============================================================================
