//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import type { UIControl } from '../rpc/types';
import { base64Bytes } from './figureRasterBytes';
//=============================================================================
// The true-color icon of a button as an image URL. The live button and its static
// SVG face both show it over the whole button, with its aspect ratio kept.
const MAX_KNOWN_ICONS = 32;
const knownIcons = new Map<string, string>();
//=============================================================================
// Null without an icon, or when its pixels cannot be drawn.
export function buttonIconUrl(icon: UIControl['icon']): string | null {
  if (!icon || !(icon.width > 0) || !(icon.height > 0) || typeof ImageData === 'undefined') {
    return null;
  }
  const key = `${icon.width}x${icon.height}:${icon.rgba}`;
  const known = knownIcons.get(key);
  if (known) return known;
  const bytes = base64Bytes(icon.rgba);
  if (bytes.byteLength !== icon.width * icon.height * 4) return null;
  const canvas = document.createElement('canvas');
  canvas.width = icon.width;
  canvas.height = icon.height;
  const context = canvas.getContext('2d');
  if (!context) return null;
  const pixels = new ImageData(icon.width, icon.height);
  pixels.data.set(bytes);
  context.putImageData(pixels, 0, 0);
  const url = canvas.toDataURL('image/png');
  // The same icon comes back with every frame: it is encoded once.
  if (knownIcons.size >= MAX_KNOWN_ICONS) knownIcons.clear();
  knownIcons.set(key, url);
  return url;
}
//=============================================================================
