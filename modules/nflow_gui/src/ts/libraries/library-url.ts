//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
// URLs of the block library files (library.json, icons) seen from a module.
// The same source runs from several places, and `import.meta.url` differs:
//   - the dev server:            /src/ts/libraries/<file>.ts, /src/ts/libraries/<lib>/<file>.ts
//   - a library render module:   /libraries/<lib>/blocks.js (postbuild bundle)
//   - the application bundles:   /app/<file>.js, /app/chunks/<file>.js
// In every case the libraries live in one `libraries/` folder: resolve it from
// the calling module instead of assuming `../libraries/` from it.
//=============================================================================
export function librariesRootUrl(moduleUrl: string): string {
  try {
    const url = new URL(moduleUrl);
    url.search = '';
    url.hash = '';
    const inLibraries = url.pathname.match(/^(.*\/libraries\/)(?:[^/]+\/)?[^/]+$/);
    if (inLibraries) {
      url.pathname = inLibraries[1];
      return url.href;
    }
    const inApp = url.pathname.match(/^(.*\/)app\/(?:chunks\/)?[^/]+$/);
    if (inApp) {
      url.pathname = `${inApp[1]}libraries/`;
      return url.href;
    }
    return new URL('../libraries/', url).href;
  } catch {
    return '../libraries/';
  }
}
//=============================================================================
/** URL of `rel` (for example `exports/Logic.svg`) in the library folder `dir`. */
export function libraryFileUrl(moduleUrl: string, dir: string, rel: string): string {
  const root = librariesRootUrl(moduleUrl);
  const folder = `${String(dir).replace(/\/+$/, '')}/`;
  try {
    return new URL(rel, new URL(folder, root)).href;
  } catch {
    return `${root}${folder}${rel}`;
  }
}
//=============================================================================
