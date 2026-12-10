//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import { afterEach, expect, it, vi } from 'vitest';
import { copyPngLater } from '../../src/desktop/clipboardImage';
//=============================================================================
afterEach(() => {
  vi.unstubAllGlobals();
});
//=============================================================================
it('writes the clipboard item at once and gives it the PNG when it arrives', async () => {
  const items: { type: string; data: Promise<Blob> }[] = [];
  class Item {
    constructor(data: Record<string, Promise<Blob>>) {
      for (const [type, value] of Object.entries(data)) items.push({ type, data: value });
    }
  }
  const write = vi.fn(async () => undefined);
  vi.stubGlobal('ClipboardItem', Item);
  vi.stubGlobal('navigator', { clipboard: { write } });
  let deliver: (bytes: Uint8Array<ArrayBuffer>) => void = () => undefined;
  const png = new Promise<Uint8Array<ArrayBuffer>>((resolve) => (deliver = resolve));
  const copied = copyPngLater(png);
  // written before the picture comes back from the engine
  expect(write).toHaveBeenCalledTimes(1);
  expect(items[0].type).toBe('image/png');
  deliver(new Uint8Array([137, 80, 78, 71]));
  await copied;
  const blob = await items[0].data;
  expect(blob.type).toBe('image/png');
  expect(blob.size).toBe(4);
});
//=============================================================================
it('fails without an image clipboard', async () => {
  vi.stubGlobal('navigator', {});
  await expect(copyPngLater(Promise.resolve(new Uint8Array(1)))).rejects.toThrow();
});
//=============================================================================
