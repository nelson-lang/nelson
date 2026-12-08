//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
// The dashboard block types are the blocks of the "dashboard" library. Their
// names are the ones of the de facto standard help pages and have no common
// prefix, so a dashboard block is recognized by its type in this set.
//=============================================================================
import dashboardManifest from '../../../../nflow_blocks/libraries/dashboard/library.json';
//=============================================================================
const DASHBOARD_TYPES: ReadonlySet<string> = new Set(
  ((dashboardManifest as { blocks?: Array<{ type?: string }> }).blocks ?? [])
    .map((b) => b.type)
    .filter((t): t is string => typeof t === 'string')
);
//=============================================================================
export function isDashboardType(type: unknown): boolean {
  return typeof type === 'string' && DASHBOARD_TYPES.has(type);
}
//=============================================================================
