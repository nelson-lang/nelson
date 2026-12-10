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
import {
  figureSavePath,
  saveFigureExport,
  withExtension,
  type FigureExportSaveDeps,
} from '../../src/panels/useFigureExport';
//=============================================================================
const BYTES = new Uint8Array([1, 2, 3]);
//=============================================================================
function deps(overrides: Partial<FigureExportSaveDeps>): FigureExportSaveDeps {
  return {
    choosePath: vi.fn(async () => undefined),
    upload: vi.fn(async () => ({})),
    download: vi.fn(),
    browserOnly: () => false,
    ...overrides,
  };
}
//=============================================================================
describe('saving a figure export', () => {
  it('writes the file the desktop chooser gives, with the extension of the format', async () => {
    const d = deps({ choosePath: vi.fn(async () => 'C:/work/plot') });
    expect(await saveFigureExport(2, 'pdf', BYTES, d)).toEqual({
      kind: 'saved',
      path: 'C:/work/plot.pdf',
    });
    expect(d.choosePath).toHaveBeenCalledWith(
      expect.objectContaining({ suggestedName: 'figure-3.pdf', filters: ['.pdf'] })
    );
    expect(d.upload).toHaveBeenCalledWith('C:/work/plot.pdf', BYTES);
    expect(d.download).not.toHaveBeenCalled();
  });
  it('does nothing when the chooser is canceled', async () => {
    const d = deps({ choosePath: vi.fn(async () => null) });
    expect(await saveFigureExport(0, 'png', BYTES, d)).toEqual({ kind: 'canceled' });
    expect(d.upload).not.toHaveBeenCalled();
    expect(d.download).not.toHaveBeenCalled();
  });
  it('downloads in a browser engine, or when no chooser can be shown', async () => {
    const wasm = deps({ browserOnly: () => true });
    expect(await saveFigureExport(0, 'png', BYTES, wasm)).toEqual({
      kind: 'downloaded',
      filename: 'figure-1.png',
    });
    expect(wasm.choosePath).not.toHaveBeenCalled();
    const page = deps({});
    expect((await saveFigureExport(0, 'svg', BYTES, page)).kind).toBe('downloaded');
    expect(page.download).toHaveBeenCalledWith('figure-1.svg', BYTES, 'svg');
  });
  it('reports a file that cannot be written', async () => {
    const d = deps({
      choosePath: vi.fn(async () => 'C:/locked.png'),
      upload: vi.fn(async () => ({ error: { message: 'cannot write file' } })),
    });
    await expect(saveFigureExport(0, 'png', BYTES, d)).rejects.toThrow('C:/locked.png');
  });
  it('keeps or adds the extension of a path', () => {
    expect(withExtension('a.PNG', 'png')).toBe('a.PNG');
    expect(withExtension('apng', 'png')).toBe('apng.png');
    expect(figureSavePath('b.svg')).toBe('b.svg');
    expect(figureSavePath('b')).toBe('b.png');
  });
});
//=============================================================================
