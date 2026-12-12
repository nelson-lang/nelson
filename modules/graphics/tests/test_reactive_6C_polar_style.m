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
% Lot 6C: setting each property must change the rendered display list,
% as it changes the rendering of the reference. Generated from the 2026-11-26 audit.
%=============================================================================
cases = { ...
  'polaraxes', 'delete(ax); h = polaraxes(f)', 'FontAngle', '''italic'''; ...
  'polaraxes', 'delete(ax); h = polaraxes(f)', 'FontWeight', '''bold'''; ...
  'polaraxes', 'delete(ax); h = polaraxes(f)', 'GridAlpha', '0.8'; ...
  'polaraxes', 'delete(ax); h = polaraxes(f)', 'GridColor', '[1 0 0]'; ...
  'polaraxes', 'delete(ax); h = polaraxes(f)', 'GridLineStyle', '''--'''; ...
  'polaraxes', 'delete(ax); h = polaraxes(f)', 'LineWidth', '2.0'; ...
  'polaraxes', 'delete(ax); h = polaraxes(f)', 'RTickLabelRotation', '30.0'; ...
  'polarline', 'delete(ax); pa = polaraxes(f); h = polarplot(pa, 0:0.1:1, 1:11)', 'AffectAutoLimits', '''off'''; ...
  'polarline', 'delete(ax); pa = polaraxes(f); h = polarplot(pa, 0:0.1:1, 1:11)', 'AlignVertexCenters', '''on'''; ...
  'ruler_polar_r', 'delete(ax); pa = polaraxes(f); h = pa.RAxis', 'Color', '[1 0 0]'; ...
  'ruler_polar_r', 'delete(ax); pa = polaraxes(f); h = pa.RAxis', 'FontAngle', '''italic'''; ...
  'ruler_polar_r', 'delete(ax); pa = polaraxes(f); h = pa.RAxis', 'FontWeight', '''bold'''; ...
  'ruler_polar_r', 'delete(ax); pa = polaraxes(f); h = pa.RAxis', 'TickLabelFormat', '''%.3f'''; ...
  'ruler_polar_theta', 'delete(ax); pa = polaraxes(f); h = pa.ThetaAxis', 'Color', '[1 0 0]'; ...
  'ruler_polar_theta', 'delete(ax); pa = polaraxes(f); h = pa.ThetaAxis', 'FontAngle', '''italic'''; ...
  'ruler_polar_theta', 'delete(ax); pa = polaraxes(f); h = pa.ThetaAxis', 'FontWeight', '''bold'''; ...
  'ruler_polar_theta', 'delete(ax); pa = polaraxes(f); h = pa.ThetaAxis', 'LineWidth', '2.0'; ...
  'ruler_polar_theta', 'delete(ax); pa = polaraxes(f); h = pa.ThetaAxis', 'TickLabelFormat', '''%.3f'''; ...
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
