//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
// A logical value of a uitable is drawn as a check box of 14 pixels, centred in its
// cell. It is dark in an editable column and greyed out otherwise. The live table and
// the SVG export draw the same box.
//=============================================================================
export const TABLE_CHECK_BOX_SIZE = 14;
//=============================================================================
// Offset of the box inside the cell content (the cell without its grid lines).
export function tableCheckBoxOffset(
  contentWidth: number,
  contentHeight: number
): { left: number; top: number } {
  return {
    left: Math.max(0, Math.round((contentWidth - TABLE_CHECK_BOX_SIZE) / 2)),
    top: Math.max(0, Math.floor((contentHeight - TABLE_CHECK_BOX_SIZE) / 2) - 1),
  };
}
//=============================================================================
// SVG elements of the box, its top left corner at (left, top).
export function tableCheckBoxSvg(
  left: number,
  top: number,
  checked: boolean,
  editable: boolean
): string {
  const border = editable ? 'rgb(97,97,97)' : 'rgb(200,200,200)';
  const mark = editable ? 'rgb(33,33,33)' : 'rgb(180,180,180)';
  const half = TABLE_CHECK_BOX_SIZE / 2;
  const box =
    `<rect x="${left + 0.5}" y="${top + 0.5}" width="${TABLE_CHECK_BOX_SIZE - 1}" ` +
    `height="${TABLE_CHECK_BOX_SIZE - 1}" fill="rgb(255,255,255)" stroke="${border}" ` +
    `stroke-width="1"/>`;
  if (!checked) return box;
  const points = [
    [2.5, 6.5],
    [4.6, 8.8],
    [half + 3.8, 2.6],
  ]
    .map(([x, y]) => `${left + x},${top + y}`)
    .join(' ');
  return (
    box +
    `<polyline points="${points}" fill="none" stroke="${mark}" stroke-width="1.3" ` +
    `stroke-linecap="square"/>`
  );
}
//=============================================================================
