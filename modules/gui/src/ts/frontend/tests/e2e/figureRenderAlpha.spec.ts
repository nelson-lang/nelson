//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import { expect, test } from '@playwright/test';
//=============================================================================
test('WebGL preserves translucent face coverage and source-over overlap', async ({ page }) => {
  await page.goto('/tests/render_compare/browser.html?canvas2d=main');
  await page.waitForFunction(() => !!window.renderComparisonFrame);
  await page.evaluate(() => {
    const identity = [1, 0, 0, 0, 0, 1, 0, 0, 0, 0, 1, 0, 0, 0, 0, 1];
    const square = (id: number, left: number, right: number, color: number[]) => ({
      id,
      revision: '1',
      positions: [left, -1, 0, right, -1, 0, right, 1, 0, left, 1, 0],
      vertexColors: [...color, ...color, ...color, ...color],
      triangleIndices: [0, 1, 2, 0, 2, 3],
      lineIndices: [],
      model: identity,
      projection: identity,
      viewport: [0, 0, 96, 64] as [number, number, number, number],
      lineColor: [0, 0, 0, 1],
      lineWidth: 1,
      drawFaces: true,
    });
    window.renderComparisonFrame({
      handle: 1,
      width: 96,
      height: 64,
      primitives: [{ kind: 'rect', x: 0, y: 0, w: 96, h: 64, fill: '#fff' }],
      webglMeshes: [square(0, -1, 0.5, [1, 0, 0, 0.4]), square(1, -0.5, 1, [0, 0, 1, 0.4])],
    });
  });
  await page.waitForFunction(() => window.renderComparisonReady());
  const png = await page.locator('#root').screenshot();
  const samples = await page.evaluate(async (base64) => {
    const image = new Image();
    image.src = `data:image/png;base64,${base64}`;
    await image.decode();
    const canvas = document.createElement('canvas');
    canvas.width = image.width;
    canvas.height = image.height;
    const context = canvas.getContext('2d')!;
    context.drawImage(image, 0, 0);
    return [12, 48, 84].map((x) => [...context.getImageData(x, 32, 1, 1).data].slice(0, 3));
  }, png.toString('base64'));
  // Red over white; blue over red over white; blue over white.
  const expected = [
    [255, 153, 153],
    [153, 92, 194],
    [153, 153, 255],
  ];
  for (let sample = 0; sample < expected.length; sample++) {
    for (let channel = 0; channel < 3; channel++) {
      expect(Math.abs(samples[sample][channel] - expected[sample][channel])).toBeLessThanOrEqual(2);
    }
  }
});
//=============================================================================
// Counts on the page: canvas depth copies tried, and occlusion queries, which only the
// peeled path issues.
type PeelProbe = { blits: number; queries: number };
// Two translucent squares that cross in depth at the middle, over an opaque square at the
// depth of the crossing that fills the lower half.
const crossingFrame = (revision: string) => {
  const identity = [1, 0, 0, 0, 0, 1, 0, 0, 0, 0, 1, 0, 0, 0, 0, 1];
  // A rectangle from y = low to y = high, at depth left on its left side, right on its right.
  const square = (id: number, [low, high]: number[], [left, right]: number[], color: number[]) => ({
    id,
    revision,
    positions: [-1, low, left, 1, low, right, 1, high, right, -1, high, left],
    vertexColors: [...color, ...color, ...color, ...color],
    triangleIndices: [0, 1, 2, 0, 2, 3],
    lineIndices: [],
    model: identity,
    projection: identity,
    viewport: [0, 0, 96, 64] as [number, number, number, number],
    lineColor: [0, 0, 0, 1],
    lineWidth: 1,
    drawFaces: true,
  });
  window.renderComparisonFrame({
    handle: 2,
    width: 96,
    height: 64,
    primitives: [{ kind: 'rect', x: 0, y: 0, w: 96, h: 64, fill: '#fff' }],
    webglMeshes: [
      square(0, [-1, 0], [0, 0], [0, 1, 0, 1]),
      square(1, [-1, 1], [-0.5, 0.5], [1, 0, 0, 0.5]),
      square(2, [-1, 1], [0.5, -0.5], [0, 0, 1, 0.5]),
    ],
  });
};
//=============================================================================
for (const canvasDepth of [true, false]) {
  test(`WebGL peels crossing translucent faces without the canvas depth (canvas depth ${canvasDepth})`, async ({
    page,
  }) => {
    await page.addInitScript((withDepth: boolean) => {
      const probe: PeelProbe = { blits: 0, queries: 0 };
      (window as unknown as { peelProbe: PeelProbe }).peelProbe = probe;
      const proto = WebGL2RenderingContext.prototype;
      // A system web view may refuse to copy the depth of its canvas: here it always does.
      proto.blitFramebuffer = function () {
        probe.blits++;
        throw new Error('depth copy refused');
      };
      const beginQuery = proto.beginQuery;
      proto.beginQuery = function (target: GLenum, query: WebGLQuery) {
        probe.queries++;
        return beginQuery.call(this, target, query);
      };
      const getContext = HTMLCanvasElement.prototype.getContext;
      HTMLCanvasElement.prototype.getContext = function (
        this: HTMLCanvasElement,
        type: string,
        options?: Record<string, unknown>
      ) {
        const attributes =
          type === 'webgl2' ? { ...options, antialias: false, depth: withDepth } : options;
        return getContext.call(this, type, attributes);
      } as typeof getContext;
    }, canvasDepth);
    await page.goto('/tests/render_compare/browser.html?canvas2d=main');
    await page.waitForFunction(() => !!window.renderComparisonFrame);
    const messages: string[] = [];
    page.on('console', (message) => messages.push(message.text()));
    // A second frame draws the opaque depth again while the first one is still bound.
    for (const revision of ['1', '2']) {
      await page.evaluate(crossingFrame, revision);
      await page.waitForFunction(() => window.renderComparisonReady());
      const png = await page.locator('#root').screenshot();
      const samples = await page.evaluate(async (base64) => {
        const image = new Image();
        image.src = `data:image/png;base64,${base64}`;
        await image.decode();
        const canvas = document.createElement('canvas');
        canvas.width = image.width;
        canvas.height = image.height;
        const context = canvas.getContext('2d')!;
        context.drawImage(image, 0, 0);
        return [
          [12, 16],
          [84, 16],
          [12, 48],
          [84, 48],
        ].map(([x, y]) => [...context.getImageData(x, y, 1, 1).data].slice(0, 3));
      }, png.toString('base64'));
      // Upper half, over white: red in front on the left, blue in front on the right.
      // Lower half: the far square lies behind the opaque green one and is hidden.
      const expected = [
        [191, 64, 128],
        [128, 64, 191],
        [128, 128, 0],
        [0, 128, 128],
      ];
      for (let sample = 0; sample < expected.length; sample++) {
        for (let channel = 0; channel < 3; channel++) {
          expect(
            Math.abs(samples[sample][channel] - expected[sample][channel])
          ).toBeLessThanOrEqual(3);
        }
      }
    }
    const probe = await page.evaluate(
      () => (window as unknown as { peelProbe: PeelProbe }).peelProbe
    );
    // Peeled, not sorted, the canvas depth never copied and no draw refused by WebGL.
    expect(probe.queries).toBeGreaterThan(0);
    expect(probe.blits).toBe(0);
    expect(messages.filter((text) => text.includes('GL_INVALID'))).toEqual([]);
  });
}
//=============================================================================
