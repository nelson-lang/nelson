//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
// The same pinned TTF files are used by native FontMetrics, WASM and the browser.
import fontSansRegular from '../../../../../../resources/fonts/liberation/LiberationSans-Regular.ttf?url';
import fontSansBold from '../../../../../../resources/fonts/liberation/LiberationSans-Bold.ttf?url';
import fontSansItalic from '../../../../../../resources/fonts/liberation/LiberationSans-Italic.ttf?url';
import fontSansBoldItalic from '../../../../../../resources/fonts/liberation/LiberationSans-BoldItalic.ttf?url';
import fontSerifRegular from '../../../../../../resources/fonts/liberation/LiberationSerif-Regular.ttf?url';
import fontSerifBold from '../../../../../../resources/fonts/liberation/LiberationSerif-Bold.ttf?url';
import fontSerifItalic from '../../../../../../resources/fonts/liberation/LiberationSerif-Italic.ttf?url';
import fontSerifBoldItalic from '../../../../../../resources/fonts/liberation/LiberationSerif-BoldItalic.ttf?url';
import fontMonoRegular from '../../../../../../resources/fonts/liberation/LiberationMono-Regular.ttf?url';
import fontMonoBold from '../../../../../../resources/fonts/liberation/LiberationMono-Bold.ttf?url';
import fontMonoItalic from '../../../../../../resources/fonts/liberation/LiberationMono-Italic.ttf?url';
import fontMonoBoldItalic from '../../../../../../resources/fonts/liberation/LiberationMono-BoldItalic.ttf?url';
//=============================================================================
type FigureFace = { family: string; weight: string; style: string; url: string };
const faces: FigureFace[] = [
  { family: 'Liberation Sans', weight: 'normal', style: 'normal', url: fontSansRegular },
  { family: 'Liberation Sans', weight: 'bold', style: 'normal', url: fontSansBold },
  { family: 'Liberation Sans', weight: 'normal', style: 'italic', url: fontSansItalic },
  { family: 'Liberation Sans', weight: 'bold', style: 'italic', url: fontSansBoldItalic },
  { family: 'Liberation Serif', weight: 'normal', style: 'normal', url: fontSerifRegular },
  { family: 'Liberation Serif', weight: 'bold', style: 'normal', url: fontSerifBold },
  { family: 'Liberation Serif', weight: 'normal', style: 'italic', url: fontSerifItalic },
  { family: 'Liberation Serif', weight: 'bold', style: 'italic', url: fontSerifBoldItalic },
  { family: 'Liberation Mono', weight: 'normal', style: 'normal', url: fontMonoRegular },
  { family: 'Liberation Mono', weight: 'bold', style: 'normal', url: fontMonoBold },
  { family: 'Liberation Mono', weight: 'normal', style: 'italic', url: fontMonoItalic },
  { family: 'Liberation Mono', weight: 'bold', style: 'italic', url: fontMonoBoldItalic },
];
let ready: Promise<void> | undefined;
//=============================================================================
export function canonicalFigureFontFamily(requested?: string): string {
  const first = requested
    ?.split(',')[0]
    .trim()
    .replace(/^["']|["']$/g, '')
    .toLowerCase();
  if (
    !first ||
    ['sans-serif', 'helvetica', 'arial', 'ms sans serif', 'liberation sans'].includes(first)
  ) {
    return 'Liberation Sans, sans-serif';
  }
  if (['serif', 'times', 'times new roman', 'ms serif', 'liberation serif'].includes(first)) {
    return 'Liberation Serif, serif';
  }
  if (
    ['monospace', 'courier', 'courier new', 'consolas', 'fixedwidth', 'liberation mono'].includes(
      first
    )
  ) {
    return 'Liberation Mono, monospace';
  }
  return requested!;
}
//=============================================================================
export function figureFontKey(requested?: string, bold?: boolean, italic?: boolean): string {
  const family = canonicalFigureFontFamily(requested).split(',')[0];
  return `${family}|${bold ? 'bold' : 'normal'}|${italic ? 'italic' : 'normal'}`;
}
//=============================================================================
export function ensureFigureFonts(): Promise<void> {
  if (!ready) {
    ready = (async () => {
      if (typeof document === 'undefined' || typeof FontFace === 'undefined' || !document.fonts) {
        return;
      }
      await Promise.all(
        faces.map(async ({ family, weight, style, url }) => {
          const face = new FontFace(family, `url("${url}") format("truetype")`, {
            weight,
            style,
          });
          document.fonts.add(face);
          await face.load();
        })
      );
    })();
  }
  return ready;
}
//=============================================================================
export function svgFigureFontStyle(used: ReadonlySet<string>): string {
  const rules = faces
    .filter(({ family, weight, style }) => used.has(`${family}|${weight}|${style}`))
    .map(
      ({ family, weight, style, url }) =>
        `@font-face{font-family:"${family}";font-weight:${weight};font-style:${style};` +
        `src:url("${url}") format("truetype")}`
    );
  return rules.length ? `<defs><style type="text/css">${rules.join('')}</style></defs>` : '';
}
//=============================================================================
