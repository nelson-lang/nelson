//=============================================================================
// Copyright (c) 2024-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
export function parseProductInputs(
  value: unknown,
  matrix = false
): { count: number; operations: string } | null {
  // The spacer '|' and blanks only place the ports on the icon. One input
  // multiplies the elements of that input ("*" or 1); in matrix mode "/"
  // alone inverts it.
  const raw = String(value ?? '').replace(/[|\s]/g, '');
  if (/^\d+$/.test(raw)) {
    const count = Number(raw);
    if (Number.isSafeInteger(count) && count >= 1) return { count, operations: '*'.repeat(count) };
  }
  if (/^[*/]+$/.test(raw) && (matrix || raw !== '/')) return { count: raw.length, operations: raw };
  return null;
}
//=============================================================================
