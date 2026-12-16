//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
export type NelsonLoadingProgress = {
  phase: 'wasm' | 'resources' | 'initializing' | 'ready';
  label: string;
  loaded?: number;
  total?: number;
};
//=============================================================================
export function createNelsonWorkerClient(): Promise<never> {
  return Promise.reject(new Error('The Wasm worker client is only available in the Wasm build.'));
}
//=============================================================================
