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
% Lot 6G: setting each property must change the rendered display list,
% as it changes the rendering of the reference. Generated from the 2026-11-26 audit.
%=============================================================================
cases = { ...
  'area', 'h = area(ax, 1:3)', 'AlignVertexCenters', '''on'''; ...
  'axes', 'h = ax', 'Projection', '''perspective'''; ...
  'axes3d', 'surf(ax, peaks(10)); view(ax, 3); h = ax', 'ClippingStyle', '''rectangle'''; ...
  'axes_color', 'surf(ax, peaks(10)); h = ax', 'ColorScale', '''log'''; ...
  'axes_lines', ...
    'ax.LineStyleOrder = {''-'',''--'','':''}; plot(ax, rand(5,8)); h = ax', ...
    'ColorOrder', '[1 0 0; 0 0 1]'; ...
  'errorbar', 'h = errorbar(ax, 1:3, 1:3, [0.1 0.1 0.1])', 'AlignVertexCenters', '''off'''; ...
  'image', 'h = image(ax, magic(4))', 'Interpolation', '''bilinear'''; ...
  'line', 'h = line(ax, 1:3, 1:3)', 'AlignVertexCenters', '''on'''; ...
  'line_markers', 'h = plot(ax, 1:10, ''o-'')', 'AlignVertexCenters', '''on'''; ...
  'line_markers', 'h = plot(ax, 1:10, ''o-'')', 'MarkerIndices', '[1 5]'; ...
  'patch', 'h = patch(ax, [0 1 1], [0 0 1], ''r'')', 'AlignVertexCenters', '''on'''; ...
  'quiver', 'h = quiver(ax, 1:3, 1:3, 1:3, 1:3)', 'AlignVertexCenters', '''on'''; ...
  'rectangle', 'h = rectangle(ax)', 'AlignVertexCenters', '''on'''; ...
  'surface', 'h = surface(ax, peaks(5))', 'AlignVertexCenters', '''on'''; ...
};
%=============================================================================
failures = {};
for k = 1:size(cases, 1)
  if ~renderChanges(cases{k, 2}, cases{k, 3}, cases{k, 4})
    failures{end + 1} = sprintf('%s.%s = %s', cases{k, 1}, cases{k, 3}, cases{k, 4});
  end
end
% every listed set() must change the rendering
if ~isempty(failures)
  error(sprintf('%d case(s) failing: %s', numel(failures), strjoin(failures, ' ; ')));
end
%=============================================================================
function ok = renderChanges(ctor, prop, valueCode)
  f = figure('Visible', 'off', 'Position', [100 100 400 300]);
  ax = axes(f);
  uf = [];
  if ~isempty(strfind(ctor, 'uf'))
    uf = uifigure('Visible', 'off');
  end
  eval([ctor ';']);
  h = h(1);
  drawnow();
  before = nelson.graphics.internal.webDisplayList(f);
  eval(['set(h, prop, ' valueCode ');']);
  drawnow();
  after = nelson.graphics.internal.webDisplayList(f);
  ok = ~isequal(before, after);
  if ~isempty(uf)
    delete(uf);
  end
  delete(f);
end
%=============================================================================
