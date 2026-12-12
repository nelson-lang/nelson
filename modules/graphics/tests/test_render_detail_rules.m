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
f = figure('Visible', 'off', 'Position', [100 100 400 300]);
ax = axes(f);
%=============================================================================
% MarkerIndices follows the number of points until it is set
h = plot(ax, 1:10, 'o-');
assert_isequal(h.MarkerIndices, 1:10);
h.YData = 1:12;
h.XData = 1:12;
assert_isequal(h.MarkerIndices, 1:12);
full = nelson.graphics.internal.webDisplayList(f);
h.MarkerIndices = [1 5];
assert_isequal(h.MarkerIndices, [1 5]);
assert_isfalse(isequal(full, nelson.graphics.internal.webDisplayList(f)));
h.YData = 1:20;
h.XData = 1:20;
assert_isequal(h.MarkerIndices, [1 5]);
cla(ax);
%=============================================================================
% AlignVertexCenters: off by default, on for errorbar; it moves the vertices of a 2D view
assert_isequal(char(get(line(ax, 1:3, 1:3), 'AlignVertexCenters')), 'off');
assert_isequal(char(get(errorbar(ax, 1:3, 1:3, [0.1 0.1 0.1]), 'AlignVertexCenters')), 'on');
cla(ax);
ctors = { ...
  @() patch(ax, [0.13 1.07 1.07], [0.11 0.11 1.03], 'r'), ...
  @() rectangle(ax, 'Position', [0.13 0.11 0.71 0.53]), ...
  @() quiver(ax, [1.13 2.07], [1.11 2.03], [0.5 0.5], [0.5 0.5]), ...
  @() surface(ax, [0.13 1.07; 0.13 1.07], [0.11 0.11; 1.03 1.03], zeros(2)), ...
  @() area(ax, [1.13 2.07 3.01], [1.11 2.03 1.07])};
for k = 1:numel(ctors)
  h = ctors{k}();
  assert_isequal(char(h.AlignVertexCenters), 'off');
  before = nelson.graphics.internal.webDisplayList(f);
  h.AlignVertexCenters = 'on';
  assert_isfalse(isequal(before, nelson.graphics.internal.webDisplayList(f)));
  h.AlignVertexCenters = 'off';
  assert_isequal(before, nelson.graphics.internal.webDisplayList(f));
  cla(ax);
end
%=============================================================================
% image Interpolation: 'bilinear' blends the pixels of an enlarged image
im = image(ax, magic(4));
assert_isequal(im.Interpolation, 'nearest');
nearest = nelson.graphics.internal.webDisplayList(f);
im.Interpolation = 'bilinear';
bilinear = nelson.graphics.internal.webDisplayList(f);
assert_isfalse(isequal(nearest, bilinear));
im.Interpolation = 'nearest';
assert_isequal(nearest, nelson.graphics.internal.webDisplayList(f));
delete(f);
%=============================================================================
