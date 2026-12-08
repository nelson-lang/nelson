%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--ADV-CLI MODE-->
%=============================================================================
% A level line going through a grid point (exactly, or within rounding) is cut
% twice there: a contour object keeps that vertex twice, contourc keeps it once.
%=============================================================================
function test_contour_grid_point_repeats()
  x = linspace(-1, 1, 31);
  [X, Y] = meshgrid(x);
  Z = X.^2 + Y.^2 - 1;
  % the circle goes through 8 grid points: (+-0.6, +-0.8) and (+-0.8, +-0.6)
  C = contourc(x, x, Z, [0 0]);
  assert_isequal(size(C, 2), 110);
  assert_isequal(C(2, 1), 109);
  f = figure('Visible', 'off');
  [M, h] = contour(x, x, Z, [0 0]);
  assert_isequal(size(M, 2), 118);
  assert_isequal(M(2, 1), 117);
  points = M(:, 2:end).';
  repeats = all(abs(diff(points)) < 1e-12, 2);
  assert_isequal(nnz(repeats), 8);
  % contourc keeps every vertex once
  points = C(:, 2:end).';
  assert_isequal(nnz(all(abs(diff(points)) < 1e-12, 2)), 0);
  close(f);
end
%=============================================================================
