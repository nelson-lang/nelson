%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--ADV-CLI MODE-->
%=============================================================================
% Layer 'bottom' keeps the axis lines and tick marks of a 2-D axes under the data:
% a line drawn on a limit covers the frame. Layer 'top' draws them over the data.
f = figure('Visible', 'off');
ax = axes(f);
plot(ax, [0 1], [1 1], 'r', 'LineWidth', 6);
xlim(ax, [0 1]);
ylim(ax, [0 1]);
assert_isequal(char(ax.Layer), 'bottom');
s = jsondecode(char(nelson.graphics.internal.webDisplayList(f)));
parts = cellfun(@(q) partOf(q), s.primitives);
assert_istrue(min(find(parts == 3)) < min(find(parts == 11)));
assert_istrue(min(find(parts == 4)) < min(find(parts == 11)));
ax.Layer = 'top';
s = jsondecode(char(nelson.graphics.internal.webDisplayList(f)));
parts = cellfun(@(q) partOf(q), s.primitives);
assert_istrue(min(find(parts == 3)) > max(find(parts == 11)));
assert_istrue(min(find(parts == 4)) > max(find(parts == 11)));
%=============================================================================
% With GPU data (pcolor), lines and ticks drawn after the data name the scene they
% follow, so the page paints them over it; drawn before, they stay under it.
cla(ax);
ax.Layer = 'bottom';
pcolor(ax, ones(5));
s = jsondecode(char(nelson.graphics.internal.webDisplayList(f)));
p = s.primitives;
decorations = p(cellfun(@(q) any(partOf(q) == [3 4 5]), p));
assert_istrue(~isempty(decorations));
assert_isfalse(any(cellfun(@(q) isfield(q, 'after'), decorations)));
ax.Layer = 'top';
s = jsondecode(char(nelson.graphics.internal.webDisplayList(f)));
p = s.primitives;
decorations = p(cellfun(@(q) any(partOf(q) == [3 4 5]), p));
assert_istrue(all(cellfun(@(q) isfield(q, 'after') && q.after > 0, decorations)));
close(f);
%=============================================================================
function part = partOf(primitive)
  part = 0;
  if isfield(primitive, 'part')
    part = primitive.part;
  end
end
%=============================================================================
