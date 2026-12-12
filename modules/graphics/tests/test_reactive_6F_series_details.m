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
% Lot 6F: setting each property must change the rendered display list,
% as it changes the rendering of the reference. Generated from the 2026-11-26 audit.
% The quiver case sets limits that cut its last arrow, which 'off' then shows.
%=============================================================================
cases = { ...
  'area', 'h = area(ax, 1:3)', 'BaseValue', '1.0'; ...
  'bar', 'h = bar(ax, 1:3)', 'EdgeColor', '''flat'''; ...
  'constantline', 'h = xline(ax, 0.5)', 'Alpha', '0.3'; ...
  'contour', '[cm, h] = contour(ax, peaks(10))', 'LabelColor', '''flat'''; ...
  'histogram2', 'h = histogram2(ax, randn(100,1), randn(100,1))', 'EdgeColor', '''auto'''; ...
  'histogram2', 'h = histogram2(ax, randn(100,1), randn(100,1))', 'ShowEmptyBins', '''on'''; ...
  'quiver', 'h = quiver(ax, 1:3, 1:3, 1:3, 1:3); xlim(ax, [1 3]); ylim(ax, [1 3])', 'Clipping', '''off'''; ...
  'surface', 'h = surface(ax, peaks(5))', 'Marker', '''+'''; ...
  'text', 'h = text(ax, 0.5, 0.5, ''hi'')', 'AffectAutoLimits', '''on'''; ...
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
