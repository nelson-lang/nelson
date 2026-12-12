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
% Dashed edges: the LineStyle of patches, areas, histograms, bars and violins,
% and the WhiskerLineStyle of box charts, reach the rendered display list.
%=============================================================================
% patch: the WebGL mesh keeps its edges and carries the dash pattern
f = figure('Visible', 'off', 'Position', [100 100 400 300]);
ax = axes(f);
h = patch(ax, [0 1 1], [0 0 1], 'r');
drawnow();
m = firstMesh(f);
assert_istrue(m.lineIndicesLength > 0);
assert_isfalse(isfield(m, 'lineDash'));
h.LineStyle = '--';
drawnow();
m = firstMesh(f);
assert_istrue(m.lineIndicesLength > 0);
assert_istrue(numel(m.lineDash) == 2);
h.LineStyle = ':';
drawnow();
m2 = firstMesh(f);
assert_isfalse(isequal(m.lineDash, m2.lineDash));
% no edges, then solid edges again from the same geometry
h.LineStyle = 'none';
drawnow();
m = firstMesh(f);
assert_isequal(m.lineIndicesLength, 0);
h.LineStyle = '-';
drawnow();
m = firstMesh(f);
assert_istrue(m.lineIndicesLength > 0);
assert_isfalse(isfield(m, 'lineDash'));
delete(f);
%=============================================================================
% area
f = figure('Visible', 'off', 'Position', [100 100 400 300]);
ax = axes(f);
h = area(ax, 1:3);
drawnow();
assert_isequal(dashedCount(f), 0);
h.LineStyle = '--';
drawnow();
assert_istrue(dashedCount(f) > 0);
delete(f);
%=============================================================================
% histogram and bar: the batched rectangles carry the dash pattern
f = figure('Visible', 'off', 'Position', [100 100 400 300]);
ax = axes(f);
h = histogram(ax, [1 2 2 3 3 3 4]);
drawnow();
r = rectsPrimitive(f);
assert_isfalse(isfield(r, 'dash'));
h.LineStyle = '-.';
drawnow();
r = rectsPrimitive(f);
assert_istrue(numel(r.dash) == 4);
h.LineStyle = 'none';
drawnow();
r = rectsPrimitive(f);
assert_isfalse(isfield(r, 'stroke'));
delete(f);
f = figure('Visible', 'off', 'Position', [100 100 400 300]);
ax = axes(f);
h = bar(ax, 1:3, 'LineStyle', ':');
drawnow();
r = rectsPrimitive(f);
assert_istrue(numel(r.dash) == 2);
delete(f);
%=============================================================================
% violinplot: the outline after the fill keeps the line style
f = figure('Visible', 'off', 'Position', [100 100 400 300]);
ax = axes(f);
h = violinplot(ax, [1 2 2 3 3 3 4 4 5]');
drawnow();
assert_isequal(dashedCount(f), 0);
h.LineStyle = '--';
drawnow();
assert_istrue(dashedCount(f) > 0);
delete(f);
%=============================================================================
% boxchart: only the whiskers are dashed
f = figure('Visible', 'off', 'Position', [100 100 400 300]);
ax = axes(f);
h = boxchart(ax, [1 2 3 4 5 6 7 8 9 10]');
drawnow();
assert_isequal(dashedCount(f), 0);
h.WhiskerLineStyle = '--';
drawnow();
n = dashedCount(f);
assert_istrue(n > 0);
h.WhiskerLineStyle = ':';
drawnow();
assert_istrue(dashedCount(f) > 0);
h.WhiskerLineStyle = '-';
drawnow();
assert_isequal(dashedCount(f), 0);
delete(f);
%=============================================================================
function m = firstMesh(f)
  s = jsondecode(nelson.graphics.internal.webDisplayList(f));
  m = s.webglMeshes;
  if iscell(m)
    m = m{1};
  else
    m = m(1);
  end
end
%=============================================================================
function r = rectsPrimitive(f)
  p = displayPrimitives(f);
  r = [];
  for k = 1:numel(p)
    if strcmp(p{k}.kind, 'rects')
      r = p{k};
      return
    end
  end
  error('no rects primitive');
end
%=============================================================================
function n = dashedCount(f)
  s = jsondecode(nelson.graphics.internal.webDisplayList(f));
  p = displayPrimitives(f);
  n = 0;
  for k = 1:numel(p)
    if isfield(p{k}, 'dash') && ~isempty(p{k}.dash)
      n = n + 1;
    end
  end
  if isfield(s, 'webglMeshes')
    m = s.webglMeshes;
    if ~iscell(m)
      m = num2cell(m);
    end
    for k = 1:numel(m)
      if isfield(m{k}, 'lineDash') && ~isempty(m{k}.lineDash)
        n = n + 1;
      end
    end
  end
end
%=============================================================================
function p = displayPrimitives(f)
  s = jsondecode(nelson.graphics.internal.webDisplayList(f));
  p = s.primitives;
  if ~iscell(p)
    p = num2cell(p);
  end
end
%=============================================================================
