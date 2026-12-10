//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import { useState } from 'react';
import { rpc } from '../rpc/client';
import { t, tf } from '../i18n';
import { chooseSavePath, type SavePathRequest } from '../components/DesktopFilePickerHost';
import { isWasmRuntime } from '../desktop/platform';
import { bytesToBase64 } from '../notebook/nlxFormat';
import { copyPngLater } from '../desktop/clipboardImage';
//=============================================================================
// The formats a figure is exported to from the page.
export const FIGURE_EXPORT_FORMATS = ['png', 'svg', 'pdf'] as const;
//=============================================================================
// The label of the save entry: a file on this computer, or the browser workspace.
export function figureSaveAsLabel(): string {
  return typeof __NELSON_WASM__ !== 'undefined' && __NELSON_WASM__
    ? t('Save to workspace…')
    : t('Save as…');
}
//=============================================================================
// The bytes of the figure drawn by the engine in a format; `queuedMessage` explains an
// export the engine cannot answer while it runs code.
export async function fetchFigureExport(
  handle: number,
  format: string,
  scale: number,
  queuedMessage: string,
  emptyMessage: string
): Promise<Uint8Array<ArrayBuffer>> {
  const result = await rpc<{ bytes?: number[]; queued?: boolean }>('figure.action', {
    handle,
    request: { action: 'export', format, scale },
  });
  if (!result.bytes) throw new Error(result.queued ? queuedMessage : emptyMessage);
  return new Uint8Array(result.bytes);
}
// The label of the button saving an export: a file chosen on this computer, or a
// download of the browser.
export function figureExportSaveLabel(format: string): string {
  return isWasmRuntime()
    ? tf('Download %1', format.toUpperCase())
    : tf('Save %1…', format.toUpperCase());
}
//=============================================================================
export interface FigureExportSaveDeps {
  /** Where to save: a path, null when canceled, undefined without a chooser. */
  choosePath: (request: SavePathRequest) => Promise<string | null | undefined>;
  upload: (path: string, bytes: Uint8Array) => Promise<{ error?: { message?: string } }>;
  download: (filename: string, bytes: Uint8Array, format: string) => void;
  /** True when the engine has no host file system (WebAssembly in a browser). */
  browserOnly: () => boolean;
}
export type FigureExportSaveResult =
  | { kind: 'saved'; path: string }
  | { kind: 'downloaded'; filename: string }
  | { kind: 'canceled' };
//=============================================================================
export function withExtension(path: string, format: string): string {
  return new RegExp(`\\.${format}$`, 'i').test(path) ? path : `${path}.${format}`;
}
//=============================================================================
// A path for "Save as": one of the export formats, PNG when it names none.
export function figureSavePath(path: string): string {
  return FIGURE_EXPORT_FORMATS.some((format) => new RegExp(`\\.${format}$`, 'i').test(path))
    ? path
    : `${path}.png`;
}
//=============================================================================
// Saves the bytes of an export: in a file the desktop chooser gives (the system one
// in a webview window), else as a download.
export async function saveFigureExport(
  handle: number,
  format: string,
  bytes: Uint8Array,
  deps: FigureExportSaveDeps
): Promise<FigureExportSaveResult> {
  const filename = `figure-${handle + 1}.${format}`;
  const picked = deps.browserOnly()
    ? undefined
    : await deps.choosePath({
        title: t('Export figure'),
        suggestedName: filename,
        filters: [`.${format}`],
        historyKey: 'desktop.export',
      });
  if (picked === undefined) {
    deps.download(filename, bytes, format);
    return { kind: 'downloaded', filename };
  }
  if (!picked) return { kind: 'canceled' };
  const path = withExtension(picked, format);
  const written = await deps.upload(path, bytes);
  if (written.error) throw new Error(t('Cannot write file: ') + path);
  return { kind: 'saved', path };
}
//=============================================================================
const EXPORT_MIME: Record<string, string> = {
  png: 'image/png',
  svg: 'image/svg+xml',
  pdf: 'application/pdf',
};
//=============================================================================
function downloadExport(filename: string, bytes: Uint8Array, format: string): void {
  const url = URL.createObjectURL(
    new Blob([bytes as unknown as BlobPart], { type: EXPORT_MIME[format] })
  );
  const anchor = document.createElement('a');
  anchor.href = url;
  anchor.download = filename;
  document.body.appendChild(anchor);
  anchor.click();
  anchor.remove();
  window.setTimeout(() => URL.revokeObjectURL(url), 1000);
}
//=============================================================================
const SAVE_DEPS: FigureExportSaveDeps = {
  choosePath: chooseSavePath,
  upload: (path, bytes) =>
    rpc<{ error?: { message?: string } }>('fs.upload', { path, data: bytesToBase64(bytes) }),
  download: downloadExport,
  browserOnly: isWasmRuntime,
};
//=============================================================================
export function useFigureExport(handle: number) {
  const [exporting, setExporting] = useState(false);
  const [exportError, setExportError] = useState('');
  const exportFigure = async (format: string, scale = 1, preview = false) => {
    setExporting(true);
    setExportError('');
    // Open synchronously so a browser does not classify the preview as a popup
    // unrelated to the click that requested it.
    const windowPreview = preview ? window.open('', '_blank') : null;
    try {
      const bytes = await fetchFigureExport(
        handle,
        format,
        scale,
        t('Export is available when execution has finished.'),
        t('No exported figure received.')
      );
      if (windowPreview) {
        const url = URL.createObjectURL(new Blob([bytes], { type: EXPORT_MIME[format] }));
        windowPreview.location.href = url;
        window.setTimeout(() => URL.revokeObjectURL(url), 60000);
      } else {
        await saveFigureExport(handle, format, bytes, SAVE_DEPS);
      }
    } catch (error) {
      windowPreview?.close();
      setExportError(error instanceof Error ? error.message : String(error));
    } finally {
      setExporting(false);
    }
  };
  // The figure as a PNG in the clipboard, as the engine draws it for an export.
  const copyFigure = async () => {
    setExporting(true);
    setExportError('');
    try {
      await copyPngLater(
        fetchFigureExport(
          handle,
          'png',
          1,
          t('Export is available when execution has finished.'),
          t('No exported figure received.')
        )
      );
    } catch {
      setExportError(t('Cannot copy the figure to the clipboard.'));
    } finally {
      setExporting(false);
    }
  };
  return { exportFigure, copyFigure, exporting, exportError };
}
//=============================================================================
