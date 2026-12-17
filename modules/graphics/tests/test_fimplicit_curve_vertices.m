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
% XData, YData and ZData of fimplicit are the vertices of the curve drawn, one row,
% its pieces separated by NaN (ZData is zero). The function is sampled on a grid of
% MeshDensity points per side over the range, then again over the extent of the curve
% found, along each automatic dimension; that extent is the automatic range.
%=============================================================================
function test_fimplicit_curve_vertices()
  f = figure('Visible', 'off');
  ax = axes('Parent', f);
  h = fimplicit(ax, @(x,y) x.^2 + y.^2 - 1);
  drawnow();
  X = h.XData;
  Y = h.YData;
  assert_isequal(size(X, 1), 1);
  assert_isequal(size(Y), size(X));
  assert_isequal(h.ZData, zeros(size(X)));
  % second grid over [-1 1]: a step of 2/150
  assert_isapprox(X(1:6), [0.162666666667 0.16 0.146666666667 0.133333333333 0.12 0.106666666667], 1e-9);
  assert_isapprox(Y(1:2), [-0.986667 -0.987114], 1e-6);
  assert_istrue(X(1) == X(end) && Y(1) == Y(end));
  assert_istrue(max(abs(X.^2 + Y.^2 - 1)) < 1e-4);
  % a vertex where the curve goes through a grid point is kept twice
  assert_isequal(numel(X), 597);
  % the density applies to both grids
  h.MeshDensity = 31;
  drawnow();
  assert_istrue(numel(h.XData) >= 110 && numel(h.XData) <= 125);
  assert_istrue(max(abs(h.XData.^2 + h.YData.^2 - 1)) < 2e-3);
  % a small curve: the extent found on the first grid clips it
  cla(ax);
  h = fimplicit(ax, @(x,y) x.^2 + y.^2 - 0.01);
  drawnow();
  assert_istrue(numel(h.XData) >= 390 && numel(h.XData) <= 400);
  assert_isapprox(h.XRange, [-0.0944444444 0.0944444444], 1e-9);
  assert_isapprox([min(h.XData) max(h.XData)], [-0.0944444444 0.0944444444], 1e-9);
  % two branches: one NaN between them
  cla(ax);
  h = fimplicit(ax, @(x,y) x.*y - 0.5);
  drawnow();
  X = h.XData;
  assert_istrue(numel(X) >= 290 && numel(X) <= 305);
  assert_isequal(nnz(isnan(X)), 1);
  valid = ~isnan(X);
  assert_istrue(max(abs(X(valid).*h.YData(valid) - 0.5)) < 1e-4);
  % a range given by the caller is sampled once
  cla(ax);
  h = fimplicit(ax, @(x,y) x.^2 + y.^2 - 1, [-3 3]);
  drawnow();
  assert_istrue(max(abs(h.XData.^2 + h.YData.^2 - 1)) < 1e-3);
  assert_isequal(h.XRange, [-3 3]);
  % only the automatic dimension is sampled again
  cla(ax);
  h = fimplicit(ax, @(x,y) x.^2 + y.^2 - 1);
  h.XRange = [-3 3];
  drawnow();
  assert_isequal(h.XRange, [-3 3]);
  assert_isapprox(h.YRange, [-1 1], 1e-12);
  % no curve: nothing to report
  cla(ax);
  h = fimplicit(ax, @(x,y) x.^2 + y.^2 + 1);
  drawnow();
  assert_istrue(isempty(h.XData));
  assert_isequal(h.XRange, [0 1]);
  close(f);
end
%=============================================================================
