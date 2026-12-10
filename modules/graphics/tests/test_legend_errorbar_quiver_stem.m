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
% Error bars, quivers and stems are listed by an automatic legend, named data1,
% data2, ... like the other series, and followed by AutoUpdate.
%=============================================================================
function test_legend_errorbar_quiver_stem()
  f = figure('Visible', 'off', 'Position', [100 100 560 420]);
  e = errorbar(1:3, 1:3, [0.1 0.2 0.3]);
  hold on;
  q = quiver(1:3, 1:3, 0.3 * ones(1, 3), 0.3 * ones(1, 3));
  s = stem(1:3, [2 1 2]);
  l = legend();
  drawnow();
  assert_isequal(l.String, {'data1', 'data2', 'data3'});
  % the names are given to the series, in the order of creation
  assert_isequal(e.DisplayName, 'data1');
  assert_isequal(q.DisplayName, 'data2');
  assert_isequal(s.DisplayName, 'data3');
  % the box keeps the size of three entries: rows of 14.5 pixels, the line of the
  % 9 point font with its ascent and descent rounded, and half a pixel
  asserts.isapprox(l.Position, [0.7399 0.7889 0.1464 0.1119], 0, 3e-3);
  % a series added later joins the legend
  s2 = stem(1:3, [1 2 1], 'DisplayName', 'last');
  drawnow();
  assert_isequal(l.String, {'data1', 'data2', 'data3', 'last'});
  % a hidden handle stays out of a new legend
  e.HandleVisibility = 'off';
  l = legend();
  assert_isequal(l.String, {'data2', 'data3', 'last'});
  close(f);
end
%=============================================================================
