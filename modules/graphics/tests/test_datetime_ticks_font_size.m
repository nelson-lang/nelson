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
% Automatic datetime ticks along x: two ticks must lie at least 1.2 label widths
% apart (a step too tight shows every other tick, or gives way to the next step),
% and a step leaving fewer than three ticks is never taken, the labels then come
% closer, and every other label is left out when they come closer than 1.04 label
% widths. The date under the labels takes one line. Every expected value below was
% measured.
%=============================================================================
cases = { ...
  21, 20, 560, {'Jan 01', 'Jan 07', 'Jan 13', 'Jan 19'}; ...
  21, 20, 400, {'Jan 01', 'Jan 08', 'Jan 15', 'Jan 22'}; ...
  21, 24, 400, {'Jan 01', '', 'Jan 15', ''}; ...
  10, 24, 400, {'Jan 01', '', 'Jan 07', ''}; ...
  45, 30, 560, {'Jan 01', '', 'Jan 29', ''}; ...
  21, 24, 560, {'Jan 01', 'Jan 07', 'Jan 13', 'Jan 19'}; ...
  21, 10, 560, {'Jan 01', 'Jan 04', 'Jan 07', 'Jan 10', 'Jan 13', 'Jan 16', 'Jan 19', 'Jan 22'}; ...
  10, 16, 560, {'Jan 01', 'Jan 03', 'Jan 05', 'Jan 07', 'Jan 09', 'Jan 11'}; ...
  10, 30, 560, {'Jan 01', 'Jan 04', 'Jan 07', 'Jan 10'}; ...
  45, 24, 560, {'Jan 01', 'Jan 15', 'Jan 29', 'Feb 12'}};
for k = 1:size(cases, 1)
  [span, fontSize, width, expected] = cases{k, :};
  f = figure('Visible', 'off', 'Position', [100 100 width 420]);
  t = datetime(2024, 1, 1) + days(0:span);
  plot(t, sin(1:span + 1));
  ax = gca;
  ax.FontSize = fontSize;
  drawnow;
  pause(0.1);
  drawnow;
  labels = ax.XTickLabel;
  asserts.isequal(labels(:)', expected);
  close(f);
end
%=============================================================================
