//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import { writeFileSync } from 'node:fs';
import { expect, test, type Page } from '@playwright/test';
import { figureCommands } from '../figureCommands';
import { waitForFigureLayout } from '../figureBars';
//=============================================================================
interface DrawnText {
  text: string;
  x: number;
  y: number;
  font: string;
}
//=============================================================================
// records the texts the figure canvases draw, at their position in the page
async function recordCanvas(page: Page) {
  await page.addInitScript(() => {
    const state = { texts: [] as DrawnText[] };
    (window as unknown as { __latexCanvas: typeof state }).__latexCanvas = state;
    const fillText = CanvasRenderingContext2D.prototype.fillText;
    CanvasRenderingContext2D.prototype.fillText = function (text, x, y, maxWidth) {
      const m = this.getTransform();
      const rect = this.canvas.getBoundingClientRect();
      const sx = rect.width / this.canvas.width;
      const sy = rect.height / this.canvas.height;
      state.texts.push({
        text: String(text),
        x: rect.left + (m.a * x + m.c * y + m.e) * sx,
        y: rect.top + (m.b * x + m.d * y + m.f) * sy,
        font: this.font,
      });
      return fillText.call(this, text, x, y, maxWidth);
    };
  });
}
//=============================================================================
async function canvasState(page: Page): Promise<{ texts: DrawnText[] }> {
  return page.evaluate(() => {
    const state = (window as unknown as { __latexCanvas: { texts: DrawnText[] } }).__latexCanvas;
    return { texts: [...state.texts] };
  });
}
//=============================================================================
async function clearCanvas(page: Page) {
  await page.evaluate(() => {
    (window as unknown as { __latexCanvas: { texts: DrawnText[] } }).__latexCanvas.texts.length = 0;
  });
}
//=============================================================================
// longest dark horizontal run of the page in rows [top, bottom] and columns [left, right]
async function longestDarkRun(
  page: Page,
  png: Buffer,
  area: { left: number; right: number; top: number; bottom: number }
): Promise<number> {
  return page.evaluate(
    async ({ base64, area }) => {
      const image = new Image();
      image.src = `data:image/png;base64,${base64}`;
      await image.decode();
      const canvas = document.createElement('canvas');
      canvas.width = image.width;
      canvas.height = image.height;
      const ctx = canvas.getContext('2d')!;
      ctx.drawImage(image, 0, 0);
      const scale = image.width / window.innerWidth;
      let longest = 0;
      for (let y = Math.round(area.top * scale); y <= Math.round(area.bottom * scale); y++) {
        let run = 0;
        for (let x = Math.round(area.left * scale); x <= Math.round(area.right * scale); x++) {
          const [r, g, b] = ctx.getImageData(x, y, 1, 1).data;
          run = Math.max(r, g, b) < 110 ? run + 1 : 0;
          longest = Math.max(longest, run / scale);
        }
      }
      return longest;
    },
    { base64: png.toString('base64'), area }
  );
}
//=============================================================================
test('sets a latex title in the live view', async ({ page }) => {
  const run = figureCommands(page, 'latex-title');
  await recordCanvas(page);
  await page.goto('/');
  await page.getByRole('tab', { name: 'Command Window', exact: true }).click();
  await expect(page.locator('.console-host').first()).toContainText('connected:', {
    timeout: 120000,
  });
  await run(
    "close('all'); f=figure('Name','Latex title'); ax=axes(f); title(ax,'$\\frac{p}{q}+\\sqrt{w}$','Interpreter','latex','FontSize',20); drawnow()"
  );
  await clearCanvas(page);
  await page.getByRole('tab', { name: /Latex title/ }).click();
  await waitForFigureLayout(page);
  // the numerator and the denominator are drawn one above the other, in a serif font
  let texts = new Map<string, DrawnText>();
  await expect
    .poll(
      async () => {
        texts = new Map();
        for (const t of (await canvasState(page)).texts) texts.set(t.text, t);
        return ['p', 'q', 'w'].filter((w) => !texts.has(w));
      },
      { timeout: 30_000 }
    )
    .toEqual([]);
  const state = await canvasState(page);
  writeFileSync(test.info().outputPath('texts.json'), JSON.stringify(state, null, 1));
  const png = await page.screenshot({ path: test.info().outputPath('latex-title.png') });
  const p = texts.get('p')!;
  const q = texts.get('q')!;
  const w = texts.get('w')!;
  expect(p.font).toMatch(/Times|serif/);
  expect(p.font).toMatch(/italic/);
  expect(Math.abs(p.x - q.x)).toBeLessThan(4);
  expect(q.y - p.y).toBeGreaterThan(12);
  // the radicand comes after the fraction, between its two lines
  expect(w.x).toBeGreaterThan(p.x + 20);
  expect(w.y).toBeGreaterThan(p.y);
  expect(w.y).toBeLessThan(q.y);
  // the fraction bar is drawn between the numerator and the denominator
  const bar = await longestDarkRun(page, png, {
    left: p.x - 15,
    right: p.x + 25,
    top: p.y + 2,
    bottom: q.y - 16,
  });
  expect(bar).toBeGreaterThan(10);
  // the radical sign covers the radicand
  const radical = await longestDarkRun(page, png, {
    left: w.x - 2,
    right: w.x + 25,
    top: w.y - 32,
    bottom: w.y - 16,
  });
  expect(radical).toBeGreaterThan(10);
  // the source text is not drawn
  expect(state.texts.map((t) => t.text).join('')).not.toContain('frac');
  await run("close('all')");
});
//=============================================================================
