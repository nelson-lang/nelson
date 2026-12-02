//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import { rpc } from '../rpc/client';
import { getCurrentDirectory } from './currentDirectory';
import { showStatusMessage } from './statusMessage';
import { tf } from '../i18n';
//=============================================================================
export interface UploadedLocalFile {
  name: string;
  path: string;
  size: number;
}
//=============================================================================
interface LocalFileDependencies {
  currentDirectory: () => { cwd: string; separator: string };
  rpc: typeof rpc;
  showStatusMessage: (message: string) => void;
}
//=============================================================================
function joinDirectory(directory: string, name: string, separator: string): string {
  const base = directory || '/workspace';
  return /[\\/]$/.test(base) ? `${base}${name}` : `${base}${separator || '/'}${name}`;
}
//=============================================================================
function safeDroppedName(name: string): string {
  const leaf = name.replaceAll('\\', '/').split('/').pop() || 'uploaded-file';
  return leaf.replace(/[/:*?"<>|]+/g, '_') || 'uploaded-file';
}
//=============================================================================
function readBrowserFile(file: File): Promise<string> {
  return new Promise<string>((resolve, reject) => {
    const reader = new FileReader();
    reader.onload = () => resolve(String(reader.result).split(',')[1] ?? '');
    reader.onerror = () => reject(reader.error);
    reader.readAsDataURL(file);
  });
}
//=============================================================================
export async function uploadLocalFiles(
  files: FileList | File[],
  targetDirectory?: string,
  dependencies: LocalFileDependencies = {
    currentDirectory: getCurrentDirectory,
    rpc,
    showStatusMessage,
  }
): Promise<UploadedLocalFile[]> {
  const list = Array.from(files);
  if (list.length === 0) return [];
  const cwd = targetDirectory || dependencies.currentDirectory().cwd || '/workspace';
  const separator = dependencies.currentDirectory().separator || '/';
  const uploaded: UploadedLocalFile[] = [];
  for (const file of list) {
    const name = safeDroppedName(file.name);
    const path = joinDirectory(cwd, name, separator);
    const data = await readBrowserFile(file);
    const result = await dependencies.rpc<{ path?: string; size?: number }>('fs.upload', {
      path,
      data,
    });
    uploaded.push({
      name,
      path: result.path || path,
      size: Number(result.size ?? file.size),
    });
  }
  dependencies.showStatusMessage(
    uploaded.length === 1
      ? tf('Uploaded %1 to %2', uploaded[0].name, cwd)
      : tf('Uploaded %1 files to %2', uploaded.length, cwd)
  );
  return uploaded;
}
//=============================================================================
