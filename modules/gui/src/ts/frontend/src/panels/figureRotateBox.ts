//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
// RotateStyle 'box' of the rotation mode: while the pointer turns an axes, only the
// outline of its plot box turns; the scene takes the view when the button is released.
//=============================================================================
export type RotateBoxSegment = [number, number, number, number];
//=============================================================================
// The twelve edges of the plot box seen from (azimuth, elevation) in degrees, fitted
// in rect ([left top width height] in pixels of the figure, from the top left), as
// [x1 y1 x2 y2] in those pixels.
export function rotateBoxSegments(
  aspect: [number, number, number],
  azimuth: number,
  elevation: number,
  rect: [number, number, number, number]
): RotateBoxSegment[] {
  const az = (azimuth * Math.PI) / 180;
  const el = (elevation * Math.PI) / 180;
  const longest = Math.max(aspect[0], aspect[1], aspect[2]) || 1;
  const half = aspect.map((value) => (value > 0 ? value : 1) / (2 * longest));
  const corners: [number, number][] = [];
  for (let k = 0; k < 8; k++) {
    const x = k & 1 ? half[0] : -half[0];
    const y = k & 2 ? half[1] : -half[1];
    const z = k & 4 ? half[2] : -half[2];
    corners.push([
      Math.cos(az) * x + Math.sin(az) * y,
      -Math.sin(el) * Math.sin(az) * x + Math.sin(el) * Math.cos(az) * y + Math.cos(el) * z,
    ]);
  }
  // the box takes the largest square that fits the axes, centered, whatever the view:
  // its size does not change while it turns
  const side = Math.min(rect[2], rect[3]);
  const scale = side / Math.sqrt(3);
  const cx = rect[0] + rect[2] / 2;
  const cy = rect[1] + rect[3] / 2;
  const point = (k: number): [number, number] => [
    cx + corners[k][0] * scale,
    cy - corners[k][1] * scale,
  ];
  const segments: RotateBoxSegment[] = [];
  for (let a = 0; a < 8; a++) {
    for (const bit of [1, 2, 4]) {
      if (!(a & bit)) {
        const [x1, y1] = point(a);
        const [x2, y2] = point(a | bit);
        segments.push([x1, y1, x2, y2]);
      }
    }
  }
  return segments;
}
//=============================================================================
