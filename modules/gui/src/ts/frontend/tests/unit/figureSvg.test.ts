//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import { describe, it, expect, vi } from 'vitest';
import { displayListToSvg } from '../../src/panels/figureSvg';
import type { DrawPrimitive, UIControl } from '../../src/rpc/types';
//=============================================================================
// The icon pixels go through a canvas, which this environment does not draw.
vi.mock('../../src/panels/buttonIcon', () => ({
  buttonIconUrl: (icon?: unknown) => (icon ? 'data:image/png;base64,ICON' : null),
}));
//=============================================================================
// polyline/polygon/segments carry vertices as a base64 LE float32 blob; encode
// test points the same way the backend does.
function encPts(points: [number, number][]): string {
  const buffer = Buffer.alloc(points.length * 8);
  points.forEach((pt, i) => {
    buffer.writeFloatLE(pt[0], i * 8);
    buffer.writeFloatLE(pt[1], i * 8 + 4);
  });
  return buffer.toString('base64');
}
function encRects(rects: [number, number, number, number][]): string {
  const buffer = Buffer.alloc(rects.length * 16);
  rects.forEach(([x, y, w, h], i) => {
    const offset = i * 16;
    buffer.writeFloatLE(x, offset);
    buffer.writeFloatLE(y, offset + 4);
    buffer.writeFloatLE(w, offset + 8);
    buffer.writeFloatLE(h, offset + 12);
  });
  return buffer.toString('base64');
}
function encMarker(
  x: number,
  y: number,
  radius: number,
  fill: [number, number, number, number] = [0, 0, 0, 0],
  edge: [number, number, number, number] = [0, 0, 0, 0]
): string {
  const buffer = Buffer.alloc(20);
  buffer.writeFloatLE(x, 0);
  buffer.writeFloatLE(y, 4);
  buffer.writeFloatLE(radius, 8);
  fill.forEach((value, i) => buffer.writeUInt8(value, 12 + i));
  edge.forEach((value, i) => buffer.writeUInt8(value, 16 + i));
  return buffer.toString('base64');
}
//=============================================================================
// The SVG exporter must mirror what FigureCanvas draws: same primitives, same
// anchoring, fonts carried through, uicontrols rendered as static widgets.
const control = (over: Partial<UIControl>): UIControl => ({
  handle: 1,
  style: 'pushbutton',
  text: '',
  x: 10,
  y: 20,
  w: 100,
  h: 30,
  value: 0,
  min: 0,
  max: 1,
  fontSize: 12,
  enabled: true,
  ...over,
});
//=============================================================================
describe('displayListToSvg: envelope', () => {
  it('emits a sized svg root with a white background rect', () => {
    const svg = displayListToSvg([], 640, 480);
    expect(svg).toContain('<svg xmlns="http://www.w3.org/2000/svg" width="640" height="480"');
    expect(svg).toContain('viewBox="0 0 640 480"');
    expect(svg).toContain('<rect x="0" y="0" width="640" height="480" fill="#ffffff"/>');
    expect(svg.trim().endsWith('</svg>')).toBe(true);
  });
});
//=============================================================================
describe('displayListToSvg: primitives', () => {
  it('maps rect with its fill', () => {
    const p: DrawPrimitive = { kind: 'rect', x: 1, y: 2, w: 3, h: 4, fill: 'rgba(245,245,245,1)' };
    expect(displayListToSvg([p], 10, 10)).toContain(
      '<rect x="1" y="2" width="3" height="4" fill="rgba(245,245,245,1)"/>'
    );
  });

  it('maps line with stroke, width and dash array', () => {
    const p: DrawPrimitive = {
      kind: 'line',
      x1: 0,
      y1: 0,
      x2: 5,
      y2: 5,
      stroke: 'rgba(0,0,0,1)',
      width: 2,
      dash: [4, 2],
    };
    const svg = displayListToSvg([p], 10, 10);
    expect(svg).toContain('<line x1="0" y1="0" x2="5" y2="5"');
    expect(svg).toContain('stroke="rgba(0,0,0,1)"');
    expect(svg).toContain('stroke-width="2"');
    expect(svg).toContain('stroke-dasharray="4,2"');
  });

  it('maps a rectangle batch with its outline dash array', () => {
    const rect = Buffer.alloc(16);
    [1, 2, 3, 4].forEach((value, i) => rect.writeFloatLE(value, i * 4));
    const p: DrawPrimitive = {
      kind: 'rects',
      count: 1,
      data: rect.toString('base64'),
      fill: 'rgba(0,0,255,1)',
      stroke: 'rgba(0,0,0,1)',
      width: 1,
      dash: [8, 4],
    };
    const svg = displayListToSvg([p], 10, 10);
    expect(svg).toContain('<rect x="1" y="2" width="3" height="4"');
    expect(svg).toContain('stroke-dasharray="8,4"');
    const solid = displayListToSvg([{ ...p, dash: undefined }], 10, 10);
    expect(solid).not.toContain('stroke-dasharray');
  });

  it('maps polyline as an unfilled stroke', () => {
    const p: DrawPrimitive = {
      kind: 'polyline',
      count: 3,
      pointsB64: encPts([
        [0, 0],
        [1, 2],
        [3, 4],
      ]),
      stroke: 'rgba(255,0,0,1)',
      width: 1,
    };
    const svg = displayListToSvg([p], 10, 10);
    expect(svg).toContain('<polyline points="0,0 1,2 3,4"');
    expect(svg).toContain('fill="none"');
    expect(svg).toContain('stroke="rgba(255,0,0,1)"');
  });

  it('maps polygon with fill and optional stroke', () => {
    const noStroke: DrawPrimitive = {
      kind: 'polygon',
      count: 3,
      pointsB64: encPts([
        [0, 0],
        [4, 0],
        [2, 3],
      ]),
      fill: 'rgba(0,0,255,1)',
    };
    const withStroke: DrawPrimitive = { ...noStroke, stroke: 'rgba(0,0,0,1)', width: 2 };
    expect(displayListToSvg([noStroke], 10, 10)).toContain(
      '<polygon points="0,0 4,0 2,3" fill="rgba(0,0,255,1)" fill-rule="evenodd"/>'
    );
    const svg = displayListToSvg([withStroke], 10, 10);
    expect(svg).toContain('stroke="rgba(0,0,0,1)" stroke-width="2"');
  });

  it('maps image with the data URI and no aspect-ratio distortion guard', () => {
    const p: DrawPrimitive = {
      kind: 'image',
      x: 5,
      y: 6,
      w: 20,
      h: 10,
      image: 'data:image/png;base64,AAAA',
    };
    const svg = displayListToSvg([p], 40, 40);
    expect(svg).toContain('preserveAspectRatio="none"');
    expect(svg).toContain('href="data:image/png;base64,AAAA"');
  });

  it('exports batched segments, markers and rectangles while skipping clip markers', () => {
    const svg = displayListToSvg(
      [
        {
          kind: 'segments',
          count: 4,
          pointsB64: encPts([
            [0, 0],
            [1, 1],
            [2, 2],
            [3, 3],
          ]),
          stroke: 'red',
          width: 2,
          dash: [1, 2],
        },
        {
          kind: 'points',
          shape: 1,
          count: 1,
          data: encMarker(4, 5, 3, [1, 2, 3, 255], [4, 5, 6, 255]),
          hasFace: true,
          hasEdge: true,
          edgeWidth: 2,
        },
        {
          kind: 'points',
          shape: 5,
          count: 1,
          data: encMarker(8, 9, 2),
          hasFace: false,
          hasEdge: false,
          edgeWidth: 0,
        },
        {
          kind: 'points',
          shape: 0,
          count: 1,
          data: encMarker(12, 13, 2, [10, 11, 12, 255]),
          hasFace: true,
          hasEdge: false,
          edgeWidth: 1,
        },
        {
          kind: 'rects',
          count: 2,
          data: encRects([
            [1, 2, 3, 4],
            [5, 6, 7, 8],
          ]),
          fill: 'blue',
          stroke: 'black',
          width: 2,
        },
        { kind: 'clip', x: 0, y: 0, w: 1, h: 1 },
        { kind: 'clipSave' },
        { kind: 'clipRestore' },
      ],
      100,
      100
    );
    expect(svg).toContain('stroke-dasharray="1,2"');
    expect(svg).toContain('<circle cx="4" cy="5" r="3" fill="rgba(1,2,3,1)"');
    expect(svg).toContain('<polygon points="');
    expect(svg).toContain('stroke="rgba(10,11,12,1)"');
    expect(svg).toContain('<rect x="5" y="6" width="7" height="8" fill="blue"');
  });

  it('drops malformed marker and rectangle batches without emitting broken SVG', () => {
    const svg = displayListToSvg(
      [
        {
          kind: 'points',
          shape: 1,
          count: 1,
          data: 'bad',
          hasFace: true,
          hasEdge: true,
          edgeWidth: 1,
        },
        { kind: 'rects', count: 1, data: 'bad' },
      ],
      10,
      10
    );
    expect(svg).not.toContain('<circle');
    expect(svg).not.toContain('stroke="#b0b0b0"');
  });
});
//=============================================================================
describe('displayListToSvg: text', () => {
  const text = (over: Partial<Extract<DrawPrimitive, { kind: 'text' }>>): DrawPrimitive => ({
    kind: 'text',
    x: 50,
    y: 60,
    text: 'hello',
    align: 'left',
    color: 'rgba(0,0,0,1)',
    size: 12,
    ...over,
  });

  it('anchors per alignment (left/center/right -> start/middle/end)', () => {
    expect(displayListToSvg([text({})], 100, 100)).toContain('text-anchor="start"');
    expect(displayListToSvg([text({ align: 'center' })], 100, 100)).toContain(
      'text-anchor="middle"'
    );
    expect(displayListToSvg([text({ align: 'right' })], 100, 100)).toContain('text-anchor="end"');
  });

  it('rotates about the anchor with a translate+rotate transform', () => {
    const svg = displayListToSvg([text({ rotation: 90 })], 100, 100);
    expect(svg).toContain('transform="translate(50,60) rotate(-90)"');
    expect(svg).toContain('<text x="0" y="0"');
  });

  it('uses the bundled faces for standard families', () => {
    expect(displayListToSvg([text({})], 100, 100)).toContain(
      'font-family="Liberation Sans, sans-serif"'
    );
    const styled = displayListToSvg([text({ font: 'serif', bold: true, italic: true })], 100, 100);
    expect(styled).toContain('font-family="Liberation Serif, serif"');
    expect(styled).toContain('font-weight="bold"');
    expect(styled).toContain('font-style="italic"');
  });

  it('escapes XML metacharacters in the text', () => {
    const svg = displayListToSvg([text({ text: 'a<b & "c">' })], 100, 100);
    expect(svg).toContain('a&lt;b &amp; &quot;c&quot;&gt;');
    expect(svg).not.toContain('a<b');
  });
});
//=============================================================================
describe('displayListToSvg: uicontrols', () => {
  it('draws controls after (above) the primitives', () => {
    const p: DrawPrimitive = { kind: 'rect', x: 0, y: 0, w: 5, h: 5, fill: 'rgba(1,2,3,1)' };
    const svg = displayListToSvg([p], 200, 200, [control({ text: 'OK' })]);
    expect(svg.indexOf('rgba(1,2,3,1)')).toBeLessThan(svg.indexOf('>OK<'));
  });

  it('pushbutton: rounded box + centered label', () => {
    const svg = displayListToSvg([], 200, 200, [control({ text: 'Go' })]);
    expect(svg).toContain('rx="3"');
    expect(svg).toContain('text-anchor="middle"');
    expect(svg).toContain('>Go<');
  });

  it('checkbox: box always, check mark only when checked', () => {
    const un = displayListToSvg([], 200, 200, [
      control({ style: 'checkbox', text: 'c', value: 0 }),
    ]);
    const chk = displayListToSvg([], 200, 200, [
      control({ style: 'checkbox', text: 'c', value: 1 }),
    ]);
    expect(un).not.toContain('<path');
    expect(chk).toContain('<path');
  });

  it('slider: thumb position follows the value fraction', () => {
    const mk = (value: number) =>
      displayListToSvg([], 200, 200, [control({ style: 'slider', value, min: 0, max: 100 })]);
    // x=10, w=100 -> value 50 puts the 10px-wide thumb at x = 10+50-5 = 55
    expect(mk(50)).toContain('<rect x="55"');
    expect(mk(0)).toContain('<rect x="5"');
    expect(mk(100)).toContain('<rect x="105"');
  });

  it('slider: the range variant draws two thumbs', () => {
    const svg = displayListToSvg([], 200, 200, [
      control({ style: 'slider', value: 20, min: 0, max: 100, data: { range: [20, 70] } }),
    ]);
    // low thumb at 10+20-5 = 25, high thumb at 10+70-5 = 75
    expect(svg).toContain('<rect x="25"');
    expect(svg).toContain('<rect x="75"');
  });

  it('lamp: a disc in its colour, no box behind it', () => {
    const svg = displayListToSvg([], 200, 200, [
      control({ style: 'lamp', w: 20, h: 20, background: '#ff0000' }),
    ]);
    // x=10, y=20, 20x20 -> centre (20, 30), radius 9
    expect(svg).toContain('<circle cx="20" cy="30" r="9" fill="#ff0000"');
    expect(svg).not.toContain('<rect x="10"');
  });

  it('switch: the thumb fills the track and slides with the state', () => {
    const off = displayListToSvg([], 200, 200, [control({ style: 'switch', value: 0 })]);
    const on = displayListToSvg([], 200, 200, [control({ style: 'switch', value: 1 })]);
    // the upright face (30 thick, 100 long) is turned around the centre (60, 35)
    expect(off).toContain('transform="rotate(90 60 35)"');
    expect(off).toContain('rx="15" fill="rgb(136,136,136)"');
    // the thumb: 2 pixels inside the track, at the Off end (bottom, turned to the left)
    expect(off).toContain('cx="60" cy="70" r="13"');
    expect(on).toContain('cx="60" cy="0" r="13"');
    // Off 7 pixels on the left, On 6 pixels on the right, upright
    expect(off).toMatch(/<text x="3" [^>]*text-anchor="end"[^>]*>Off<\/text>/);
    expect(off).toMatch(/<text x="116" [^>]*text-anchor="start"[^>]*>On<\/text>/);
  });

  it('switch: a toggle draws a ring and a lever leaning to the state', () => {
    const face = (value: number): string =>
      displayListToSvg([], 200, 200, [
        control({
          style: 'switch',
          value,
          w: 40,
          h: 90,
          data: { kind: 'toggle', vertical: true },
        }),
      ]);
    const off = face(0);
    // the ring at the pivot, the centre of the switch
    expect(off).toMatch(/cx="30" cy="65" r="13\.6/);
    expect(off.match(/<path /g)).toHaveLength(2);
    expect(off).not.toEqual(face(1));
    // On above, Off below
    expect(off).toMatch(/<text x="30" y="10" [^>]*>On<\/text>/);
  });

  it('switch: a rocker presses the half of its state', () => {
    const face = (value: number): string =>
      displayListToSvg([], 200, 200, [
        control({
          style: 'switch',
          value,
          w: 40,
          h: 90,
          data: { kind: 'rocker', vertical: true },
        }),
      ]);
    expect(face(0)).toContain('fill="rgb(166,166,166)"');
    expect(face(0)).not.toContain('fill="rgb(191,191,191)"');
    expect(face(1)).toContain('fill="rgb(191,191,191)"');
    // the line between the halves
    expect(face(0)).toContain('<line x1="10" y1="69" x2="50" y2="69"');
    expect(face(1)).toContain('<line x1="10" y1="63" x2="50" y2="63"');
  });

  it('gauge: draws scale ticks, numeric labels and a red needle', () => {
    const svg = displayListToSvg([], 200, 200, [
      control({
        style: 'gauge',
        value: 75,
        min: 0,
        max: 100,
        w: 120,
        h: 120,
        data: { shape: 'circular', major: [0, 50, 100], labels: ['0', '50', '100'] },
      }),
    ]);
    expect(svg).toContain('rgb(200,30,30)');
    expect(svg).toContain('>50<');
  });

  it('knob: draws ticks and a red triangle pointer', () => {
    const svg = displayListToSvg([], 200, 200, [
      control({
        style: 'knob',
        value: 50,
        min: 0,
        max: 100,
        w: 120,
        h: 120,
        data: { discrete: false, major: [0, 50, 100], labels: ['0', '50', '100'] },
      }),
    ]);
    expect(svg).toContain('rgb(196,38,46)');
    expect(svg).toContain('<polygon');
  });

  it('knob: keeps a small authored face visible with ticks outside its position', () => {
    const svg = displayListToSvg([], 200, 200, [
      control({ style: 'knob', x: 50, y: 50, w: 70, h: 70, min: 0, max: 6, value: 1 }),
    ]);
    expect(svg).toContain('r="34"');
    expect(svg).toContain('rgb(196,38,46)');
    expect(svg).toContain('<line');
  });

  it('discrete knob: retains its face and item labels at the default size', () => {
    const svg = displayListToSvg([], 200, 200, [
      control({
        style: 'knob',
        w: 60,
        h: 60,
        value: 1,
        items: ['Off', 'On'],
        data: { discrete: true },
      }),
    ]);
    expect(svg).toContain('r="28"');
    expect(svg).toContain('>Off<');
    expect(svg).toContain('>On<');
  });

  it('tree: draws the node rows', () => {
    const svg = displayListToSvg([], 200, 200, [
      control({
        style: 'tree',
        w: 150,
        h: 120,
        data: {
          nodes: [
            {
              text: 'Fruits',
              expanded: true,
              children: [{ text: 'Apple', children: [{ text: 'Gala' }] }, { text: 'Banana' }],
            },
          ],
        },
      }),
    ]);
    expect(svg).toContain('>Fruits<');
    expect(svg).toContain('>Apple<');
    expect(svg).toContain('>Banana<');
    // Apple is collapsed: its child row is hidden
    expect(svg).not.toContain('>Gala<');
  });

  it('tree: a collapsed node hides its children', () => {
    const svg = displayListToSvg([], 200, 200, [
      control({
        style: 'tree',
        w: 150,
        h: 120,
        data: { nodes: [{ text: 'Fruits', children: [{ text: 'Apple' }] }] },
      }),
    ]);
    expect(svg).toContain('>Fruits<');
    expect(svg).not.toContain('>Apple<');
  });

  it('edit: a multi-line value lays out on separate lines', () => {
    const svg = displayListToSvg([], 200, 200, [
      control({ style: 'edit', text: 'A\nB\nC', w: 120, h: 80 }),
    ]);
    const texts = svg.match(/<text /g) ?? [];
    expect(texts.length).toBeGreaterThanOrEqual(3);
  });

  it('panel: unfilled bordered box with its title', () => {
    const svg = displayListToSvg([], 200, 200, [control({ style: 'panel', text: 'My Panel' })]);
    expect(svg).toContain('fill="none"');
    expect(svg).toContain('>My Panel<');
  });

  it('frame: filled bordered box using its BackgroundColor', () => {
    const svg = displayListToSvg([], 200, 200, [
      control({ style: 'frame', background: 'rgb(245,245,245)', foreground: 'rgb(33,33,33)' }),
    ]);
    expect(svg).toContain('fill="rgb(245,245,245)"');
    expect(svg).toContain('stroke="rgb(33,33,33)"');
  });

  it('popupmenu shows its current entry', () => {
    const svg = displayListToSvg([], 200, 200, [
      control({ style: 'popupmenu', text: '', items: ['alpha', 'beta'] }),
    ]);
    expect(svg).toContain('>alpha<');
  });

  it('popupmenu: the selected entry, a separator and a drop-down arrow', () => {
    const svg = displayListToSvg([], 200, 200, [
      control({ style: 'popupmenu', items: ['alpha', 'beta'], value: 2 }),
    ]);
    expect(svg).toContain('>beta<');
    expect(svg).not.toContain('>alpha<');
    // h=30: the arrow is 7 wide, centred 12.5 from the right edge (x+w = 110)
    expect(svg).toContain('<polygon points="94,32.76 101,32.76 97.5,37.24"');
    expect(svg).toContain('<line x1="88" y1="23" x2="88" y2="47"');
  });

  it('pushbutton: filled with its BackgroundColor, unless pressed', () => {
    const red = displayListToSvg([], 200, 200, [control({ background: 'rgb(255,0,0)' })]);
    expect(red).toContain('<rect x="10" y="20" width="100" height="30" rx="3" fill="rgb(255,0,0)"');
    const plain = displayListToSvg([], 200, 200, [control({})]);
    expect(plain).toContain('fill="#e8e8e8"');
    const pressed = displayListToSvg([], 200, 200, [
      control({ style: 'togglebutton', value: 1, background: 'rgb(255,0,0)' }),
    ]);
    expect(pressed).toContain('fill="#cfcfcf"');
  });

  it('pushbutton: its icon fills the box with its aspect ratio kept, under the label', () => {
    const svg = displayListToSvg([], 200, 200, [
      control({ text: 'Go', icon: { width: 2, height: 1, rgba: 'AP8A/wD/AP8=' } }),
    ]);
    const image =
      '<image x="10" y="20" width="100" height="30" preserveAspectRatio="xMidYMid meet" ' +
      'href="data:image/png;base64,ICON"/>';
    expect(svg).toContain(image);
    expect(svg.indexOf('<rect x="10"')).toBeLessThan(svg.indexOf(image));
    expect(svg.indexOf(image)).toBeLessThan(svg.indexOf('>Go<'));
    expect(displayListToSvg([], 200, 200, [control({ text: 'Go' })])).not.toContain('<image');
  });

  it('text: BackgroundColor fill, string at the top placed by its alignment', () => {
    const mk = (over: Partial<UIControl>) =>
      displayListToSvg([], 200, 200, [control({ style: 'text', text: 'Hi', ...over })]);
    const filled = mk({ background: 'rgb(0,255,0)', hAlign: 'center' });
    expect(filled).toContain('<rect x="10" y="20" width="100" height="30" fill="rgb(0,255,0)"/>');
    // centred on x + w/2, baseline 0.95 font size under the top
    expect(filled).toMatch(/<text x="60" y="31\.4" [^>]*text-anchor="middle"/);
    expect(mk({ hAlign: 'left' })).toMatch(/<text x="12" [^>]*text-anchor="start"/);
    expect(mk({ hAlign: 'right' })).toMatch(/<text x="108" [^>]*text-anchor="end"/);
    expect(mk({})).not.toContain('<rect x="10"');
    // an empty label still paints its background
    expect(mk({ text: '', background: 'rgb(0,255,0)' })).toContain('fill="rgb(0,255,0)"');
  });

  it('text: a uilabel follows its VerticalAlignment, a uicontrol text sits at the top', () => {
    const mk = (over: Partial<UIControl>) =>
      displayListToSvg([], 200, 200, [control({ style: 'text', text: 'Hi', ...over })]);
    // a box 30 high from y=20, font 12: one line is 14.4 high
    expect(mk({ vAlign: 'top' })).toMatch(/<text x="60" y="31\.4"/);
    expect(mk({ vAlign: 'center' })).toMatch(/<text x="60" y="39\.2"/);
    expect(mk({ vAlign: 'bottom' })).toMatch(/<text x="60" y="47"/);
  });

  it('text and buttons set as math draw the layout of the engine', () => {
    const math = {
      width: 40,
      ascent: 20,
      descent: 6,
      runs: [
        {
          t: 'p',
          x: 10,
          y: 8,
          size: 15,
          family: 'serif',
          bold: false,
          italic: true,
          centered: true,
        },
      ],
      rules: [[2, 3, 18, 3, 18, 4, 2, 4]],
    };
    const label = displayListToSvg([], 200, 200, [
      control({ style: 'text', text: '$\\frac{p}{q}$', vAlign: 'center', data: { math } }),
    ]);
    // the block of 40 centered on x 60 starts at 40; its baseline is centered on y 35
    expect(label).toContain(
      '<text x="50" y="34" xml:space="preserve" font-size="15" font-family="Liberation Serif, serif" font-style="italic" ' +
        'text-anchor="middle" fill="#000000">p</text>'
    );
    expect(label).toContain('<polygon points="42,39 58,39 58,38 42,38" fill="#000000"/>');
    expect(label).not.toContain('frac');
    const top = displayListToSvg([], 200, 200, [
      control({ style: 'text', text: 'x', hAlign: 'left', data: { math } }),
    ]);
    expect(top).toContain('<text x="20" y="32"');
    const button = displayListToSvg([], 200, 200, [
      control({ style: 'pushbutton', text: '$p$', data: { math } }),
    ]);
    expect(button).toContain('font-style="italic"');
    expect(button).not.toContain('>$p$<');
    const radio = displayListToSvg([], 200, 200, [
      control({ style: 'radiobutton', text: '$p$', data: { math } }),
    ]);
    expect(radio).not.toContain('>$p$<');
    expect(radio).toContain('<polygon');
  });

  it('a run with its own color is drawn in it, the others in the text color', () => {
    const run = {
      x: 0,
      y: 0,
      size: 15,
      family: 'sans-serif',
      italic: false,
      centered: false,
    };
    const math = {
      width: 60,
      ascent: 14,
      descent: 4,
      runs: [
        { ...run, t: 'Bold', bold: true },
        { ...run, t: 'red', x: 30, bold: false, color: '#ff0000' },
      ],
      rules: [],
    };
    const svg = displayListToSvg([], 200, 200, [
      control({ style: 'text', text: '<b>Bold</b>', foreground: '#212121', data: { math } }),
    ]);
    expect(svg).toMatch(/font-weight="bold" text-anchor="start" fill="#212121">Bold<\/text>/);
    expect(svg).toMatch(/text-anchor="start" fill="#ff0000">red<\/text>/);
  });

  it('labels carry the font name, weight and angle of the control', () => {
    const svg = displayListToSvg([], 200, 200, [
      control({ style: 'text', text: 'Hi', fontFamily: '"Courier New", monospace', bold: true }),
    ]);
    expect(svg).toContain('font-family="Liberation Mono, monospace" font-weight="bold"');
    expect(svg).not.toMatch(/<text[^>]+font-style=/);
  });

  it('listbox: every visible entry, the selected one on a gray band', () => {
    const svg = displayListToSvg([], 200, 200, [
      control({ style: 'listbox', items: ['A', 'B', 'C'], value: 2, h: 70 }),
    ]);
    expect(svg).toContain('>A<');
    expect(svg).toContain('>B<');
    expect(svg).toContain('>C<');
    // rows are 18 high (font 12): the band covers the second row, inside the border
    expect(svg).toContain('<rect x="11" y="38" width="98" height="18" fill="rgb(200,200,200)"/>');
    expect(svg.match(/rgb\(200,200,200\)/g)).toHaveLength(1);
    // everything fits: no scrollbar
    expect(svg).not.toContain('rgb(240,240,240)');
  });

  it('listbox: scrolls to the selection and shows a scrollbar when entries overflow', () => {
    const items = ['A', 'B', 'C', 'D', 'E', 'F', 'G', 'H'];
    const svg = displayListToSvg([], 200, 200, [
      control({ style: 'listbox', items, value: 6, h: 60 }),
    ]);
    // three rows fit: D, E and the selected F on the last one
    expect(svg).not.toContain('>C<');
    expect(svg).toContain('>D<');
    expect(svg).toContain('>F<');
    expect(svg).not.toContain('>G<');
    expect(svg).toContain('<rect x="11" y="56" width="86" height="18" fill="rgb(200,200,200)"/>');
    expect(svg).toContain('<rect x="98" y="20" width="12" height="60" fill="rgb(240,240,240)"/>');
    expect(svg).toContain('fill="rgb(190,190,190)"');
  });

  it('listbox: a multiple selection highlights each selected entry', () => {
    const svg = displayListToSvg([], 200, 200, [
      control({
        style: 'listbox',
        items: ['A', 'B', 'C'],
        value: 1,
        h: 70,
        data: { multiselect: true, selected: [1, 3] },
      }),
    ]);
    expect(svg.match(/rgb\(200,200,200\)/g)).toHaveLength(2);
  });

  it('table: header, numbered rows and cell text on a grid', () => {
    const svg = displayListToSvg([], 400, 300, [
      control({
        style: 'table',
        x: 0,
        y: 0,
        w: 234,
        h: 100,
        fontSize: 8,
        foreground: 'rgb(33,33,33)',
        data: {
          columns: ['A', 'B'],
          columnWidths: [96, 97],
          headerHeight: 27,
          rowHeight: 24,
          rowHeaderWidth: 40,
          numberedRows: true,
          rowLabels: ['1', '2', '3', '4'],
          rowColors: ['#fff', 'rgb(245,245,245)'],
          styles: [
            {
              background: '#ff0',
              color: '#f00',
              bold: true,
              italic: false,
              fontFamily: '',
              align: 'right',
            },
          ],
          cellStyles: [[], [0, 0]],
          rows: [
            ['16', '2'],
            ['5', '11'],
            ['9', '7'],
            ['4', '14'],
          ],
        },
      }),
    ]);
    expect(svg).toMatch(
      /<svg x="40" y="0" width="95" height="26"[^>]*><text x="4" y="13\.5"[^>]*>A</
    );
    expect(svg).toMatch(/<svg x="136" y="0" width="96" height="26"[^>]*><text[^>]*>B</);
    expect(svg).toMatch(/<text x="20" y="12" [^>]*text-anchor="middle"[^>]*>1</);
    expect(svg).toMatch(/font-weight="bold" fill="#f00" text-anchor="end"[^>]*>11</);
    expect(svg).toContain('>7<');
    expect(svg).not.toContain('>14<');
    expect(svg).toContain('<rect x="40" y="51" width="96" height="24" fill="#ff0"/>');
  });

  it('table: fixed column widths are kept, the others share what is left', () => {
    const svg = displayListToSvg([], 400, 300, [
      control({
        style: 'table',
        x: 0,
        y: 0,
        w: 234,
        h: 100,
        data: { columns: ['A', 'B', 'C'], columnWidths: [40, null, null], rows: [] },
      }),
    ]);
    // The automatic columns share the width after the fixed column, gutter and frame.
    expect(svg).toMatch(/<svg x="74" y="0" width="78\.5"[^>]*><text[^>]*>B</);
    expect(svg).toMatch(/<svg x="153\.5" y="0" width="78\.5"[^>]*><text[^>]*>C</);
  });

  it('table: cell text starts on a whole pixel whatever the column width', () => {
    const svg = displayListToSvg([], 400, 300, [
      control({
        style: 'table',
        x: 0,
        y: 0,
        w: 176,
        h: 100,
        data: { columns: ['A', 'B'], rows: [] },
      }),
    ]);
    // The second cell starts at 105.5 inside the frame; its text is snapped to a pixel.
    expect(svg).toMatch(/<svg x="104\.5" y="0"[^>]*><text x="4\.5" [^>]*>B</);
  });

  it('table: a logical value is a check box centred in its cell', () => {
    const svg = displayListToSvg([], 400, 300, [
      control({
        style: 'table',
        x: 0,
        y: 0,
        w: 200,
        h: 100,
        data: {
          columns: ['A', 'B'],
          columnWidths: [80, 80],
          rowHeight: 23,
          headerHeight: 27,
          rowHeaderWidth: 0,
          rows: [['true', 'false']],
          editable: [true, false],
          checks: [[1, 0]],
        },
      }),
    ]);
    // no text for a logical value
    expect(svg).not.toContain('>true<');
    // checked box of the editable column: dark frame and mark; 79 pixels of content
    expect(svg).toContain(
      '<rect x="33.5" y="30.5" width="13" height="13" fill="rgb(255,255,255)" ' +
        'stroke="rgb(97,97,97)" stroke-width="1"/><polyline'
    );
    // unchecked box of the read-only column: greyed frame, no mark
    expect(svg).toContain(
      '<rect x="113.5" y="30.5" width="13" height="13" fill="rgb(255,255,255)" ' +
        'stroke="rgb(200,200,200)" stroke-width="1"/>'
    );
    expect(svg.match(/<polyline/g)?.length).toBe(1);
  });

  it('tabgroup: only the tab bar, the selected tab standing out', () => {
    const svg = displayListToSvg([], 400, 300, [
      control({
        style: 'tabgroup',
        w: 300,
        h: 200,
        items: ['One', 'Two'],
        value: 2,
        data: { tabLocation: 'top', tabBarSize: 23 },
      }),
    ]);
    expect(svg).toContain('<rect x="10" y="20" width="300" height="23" fill="rgb(224,224,224)"/>');
    expect(svg).toMatch(/fill="rgb\(224,224,224\)" stroke="rgb\(176,176,176\)"\/><text[^>]*>One</);
    expect(svg).toMatch(/fill="#ffffff" stroke="rgb\(176,176,176\)"\/><text[^>]*>Two</);
    // nothing covers the page under the bar
    expect(svg).not.toContain('height="200"');
  });

  it('tabgroup: the selected tab takes the colour of its page', () => {
    const svg = displayListToSvg([], 400, 300, [
      control({
        style: 'tabgroup',
        w: 300,
        h: 200,
        items: ['One', 'Two'],
        value: 1,
        data: { tabLocation: 'top', tabBarSize: 23, pageColor: 'rgb(255,0,0)' },
      }),
    ]);
    expect(svg).toMatch(/fill="rgb\(255,0,0\)" stroke="rgb\(176,176,176\)"\/><text[^>]*>One</);
    expect(svg).toMatch(/fill="rgb\(224,224,224\)" stroke="rgb\(176,176,176\)"\/><text[^>]*>Two</);
  });

  it('tabgroup: a bottom bar sits on the lower edge', () => {
    const svg = displayListToSvg([], 400, 300, [
      control({
        style: 'tabgroup',
        w: 300,
        h: 200,
        items: ['One'],
        value: 1,
        data: { tabLocation: 'bottom', tabBarSize: 23 },
      }),
    ]);
    expect(svg).toContain('<rect x="10" y="197" width="300" height="23" fill="rgb(224,224,224)"/>');
  });

  it('unknown/rich styles degrade to a bordered box (no crash)', () => {
    const svg = displayListToSvg([], 200, 200, [control({ style: 'table', text: '' })]);
    expect(svg).toContain('stroke="#b0b0b0"');
    expect(svg).toContain('</svg>');
  });

  it('renders remaining basic controls and a vertical ranged slider', () => {
    const svg = displayListToSvg([], 200, 200, [
      control({ style: 'text', text: 'caption' }),
      control({ style: 'spinner', text: '12.5' }),
      control({ style: 'date', text: '2026-12-16' }),
      control({ style: 'radiobutton', text: 'choice', value: 1 }),
      control({ style: 'togglebutton', text: 'pressed', value: 1 }),
      control({ style: 'listbox', text: '', items: [] }),
      control({
        style: 'slider',
        w: 30,
        h: 100,
        value: 50,
        min: 0,
        max: 100,
        data: { vertical: true, range: [20, 80], major: [0, 50, 200], minor: [0, 25] },
      }),
    ]);
    expect(svg).toContain('>caption<');
    expect(svg).toContain('>12.5<');
    expect(svg).toContain('>2026-12-16<');
    expect(svg).toContain('fill="#333333"');
    expect(svg).toContain('fill="#cfcfcf"');
    expect(svg.match(/width="10" height="8"/g)).toHaveLength(2);
  });

  it('renders linear, semicircular and ninety-degree gauges', () => {
    const linear = displayListToSvg([], 200, 200, [
      control({
        style: 'gauge',
        value: 25,
        min: 0,
        max: 100,
        data: { shape: 'linear', vertical: true, major: [0, 100], minor: [0, 50, 100] },
      }),
    ]);
    const semicircular = displayListToSvg([], 200, 200, [
      control({ style: 'gauge', w: 120, h: 80, data: { shape: 'semicircular' } }),
    ]);
    const ninety = displayListToSvg([], 200, 200, [
      control({ style: 'gauge', w: 120, h: 120, data: { shape: 'ninetydegree' } }),
    ]);
    expect(linear).toContain('rgb(200,30,30)');
    expect(semicircular).toContain('<polyline');
    expect(ninety).toContain('<polygon');
  });
});
//=============================================================================
describe('displayListToSvg: button label alignment', () => {
  const texts = (svg: string) =>
    Array.from(svg.matchAll(/<text x="([^"]+)" y="([^"]+)"[^>]*text-anchor="([^"]+)"/g)).map(
      (m) => ({ x: Number(m[1]), y: Number(m[2]), anchor: m[3] })
    );

  it('keeps a centered label by default', () => {
    const [t] = texts(displayListToSvg([], 200, 200, [control({ text: 'X', h: 100 })]));
    expect(t).toEqual({ x: 60, y: 70, anchor: 'middle' });
  });

  it('puts the label at the bottom right, one line per text row', () => {
    const c = control({ text: 'top\nbottom', h: 100, hAlign: 'right', vAlign: 'bottom' });
    const [first, second] = texts(displayListToSvg([], 200, 200, [c]));
    expect(first.anchor).toBe('end');
    expect(first.x).toBe(106);
    expect(second.y).toBeCloseTo(20 + 100 - 4 - 14.4 / 2, 6);
    expect(first.y).toBeLessThan(second.y);
  });

  it('puts the label at the top left', () => {
    const c = control({ text: 'X', h: 100, hAlign: 'left', vAlign: 'top' });
    const [t] = texts(displayListToSvg([], 200, 200, [c]));
    expect(t.anchor).toBe('start');
    expect(t.x).toBe(14);
    expect(t.y).toBeCloseTo(20 + 4 + 14.4 / 2, 6);
  });
});
//=============================================================================
