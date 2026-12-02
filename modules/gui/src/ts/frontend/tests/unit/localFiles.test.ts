//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import { describe, expect, it, vi } from 'vitest';
import { uploadLocalFiles } from '../../src/desktop/localFiles';
//=============================================================================
function deps() {
  const rpc = vi.fn(async (_method: string, params: { path?: string; data?: string }) => ({
    path: params.path,
    size: atob(params.data ?? '').length,
  }));
  return {
    currentDirectory: () => ({ cwd: '/workspace', separator: '/' }),
    rpc,
    showStatusMessage: vi.fn(),
  };
}
//=============================================================================
describe('local browser files', () => {
  it('uploads files into the current Nelson folder', async () => {
    const d = deps();
    const result = await uploadLocalFiles([new File(['hello'], 'notes.txt')], undefined, d);

    expect(d.rpc).toHaveBeenCalledWith('fs.upload', {
      path: '/workspace/notes.txt',
      data: btoa('hello'),
    });
    expect(result).toEqual([{ name: 'notes.txt', path: '/workspace/notes.txt', size: 5 }]);
    expect(d.showStatusMessage).toHaveBeenCalledWith('Uploaded notes.txt to /workspace');
  });

  it('treats uploaded Nelson scripts as workspace files', async () => {
    const d = deps();
    const result = await uploadLocalFiles([new File(['x = 1'], 'demo.m')], '/workspace', d);

    expect(result).toEqual([{ name: 'demo.m', path: '/workspace/demo.m', size: 5 }]);
  });

  it('treats uploaded NFlow models as workspace files', async () => {
    const d = deps();
    const result = await uploadLocalFiles([new File(['{}'], 'logic.nflow')], '/workspace', d);

    expect(d.rpc).toHaveBeenCalledWith('fs.upload', {
      path: '/workspace/logic.nflow',
      data: btoa('{}'),
    });
    expect(result).toEqual([{ name: 'logic.nflow', path: '/workspace/logic.nflow', size: 2 }]);
  });

  it('sanitizes dropped filenames before writing to the virtual filesystem', async () => {
    const d = deps();
    await uploadLocalFiles([new File(['x'], '../bad:name.wav')], '/workspace', d);

    expect(d.rpc).toHaveBeenCalledWith(
      'fs.upload',
      expect.objectContaining({ path: '/workspace/bad_name.wav' })
    );
  });
});
//=============================================================================
