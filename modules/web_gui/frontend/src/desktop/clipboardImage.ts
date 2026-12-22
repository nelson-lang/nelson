//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
export async function copyPngDataUrl(dataUrl: string): Promise<void> {
  if (!navigator.clipboard?.write || typeof ClipboardItem === 'undefined') {
    throw new Error('Image clipboard API unavailable');
  }
  // Browsers such as Safari require write() to start in the user gesture.
  const blob = fetch(dataUrl).then((response) => response.blob());
  await navigator.clipboard.write([new ClipboardItem({ 'image/png': blob })]);
}
//=============================================================================
const retryButtonId = 'nelson-copy-image-retry';
let latestRequest = 0;
//=============================================================================
export function offerClipboardRetry(dataUrl: string): HTMLButtonElement {
  document.getElementById(retryButtonId)?.remove();
  const button = document.createElement('button');
  button.id = retryButtonId;
  button.textContent = 'Copy image';
  button.style.cssText = 'position:fixed;right:18px;bottom:42px;z-index:10000;padding:8px 14px';
  button.onclick = () =>
    void copyPngDataUrl(dataUrl)
      .then(() => button.remove())
      .catch(() => undefined);
  document.body.appendChild(button);
  return button;
}
//=============================================================================
export async function handleClipboardImage(dataUrl: string): Promise<void> {
  const request = ++latestRequest;
  document.getElementById(retryButtonId)?.remove();
  try {
    await copyPngDataUrl(dataUrl);
  } catch {
    if (request === latestRequest) offerClipboardRetry(dataUrl);
  }
}
//=============================================================================
