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
% An automatic XRange / YRange of fimplicit reports the extent of the curve drawn
% on the default interval ([0 1] without a curve); the axes limits follow it.
% Expected values come from the reference.
%=============================================================================
f = figure('Visible', 'off');
ax = axes(f);
cases = {
  @(x,y) x.^2+y.^2-1, [-1 1], [-1 1]
  @(x,y) x.^2+y.^2-4, [-2 2], [-2 2]
  @(x,y) (x-1).^2+y.^2-1, [0 2], [-1 1]
  @(x,y) x.^2/9+y.^2-1, [-3 3], [-1 1]
  @(x,y) y-x, [-5 5], [-5 5]
  @(x,y) x.*y-1, [-5 5], [-5 5]
  @(x,y) x.^2+y.^2+1, [0 1], [0 1]
  @(x,y) x.^2+y.^2-0.01, [-0.0944444444 0.0944444444], [-0.0944444444 0.0944444444]
  @(x,y) x.^2+y.^2-0.5, [-0.7063492063 0.7063492063], [-0.7063492063 0.7063492063]
  @(x,y) y-x.^2, [-2.23582089552 2.23582089552], [0 5]
};
for k = 1:size(cases, 1)
  cla(ax);
  h = fimplicit(ax, cases{k, 1});
  drawnow();
  assert_isapprox(h.XRange, cases{k, 2}, 1e-6);
  assert_isapprox(h.YRange, cases{k, 3}, 1e-6);
  assert_isequal(h.XRangeMode, 'auto');
  assert_isequal(h.YRangeMode, 'auto');
  assert_isapprox(ax.XLim, cases{k, 2}, 1e-6);
  assert_isapprox(ax.YLim, cases{k, 3}, 1e-6);
end
%=============================================================================
% a range given by the caller is kept
cla(ax);
h = fimplicit(ax, @(x,y) x.^2+y.^2-1, [-3 3]);
drawnow();
assert_isequal(h.XRange, [-3 3]);
assert_isequal(h.YRange, [-3 3]);
assert_isequal(h.XRangeMode, 'manual');
% back to 'auto': the curve is sampled on the default interval again
h.XRangeMode = 'auto';
h.YRangeMode = 'auto';
drawnow();
assert_isapprox(h.XRange, [-1 1], 1e-6);
close(f);
%=============================================================================
