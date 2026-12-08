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
% LineStyleCyclingMethod: 'aftercolor' cycles the colors, then the line styles;
% 'beforecolor' the line styles, then the colors; 'withcolor' both together. Changing it
% restyles the series that follow the orders.
%=============================================================================
function test_line_style_cycling_method()
  co = [1 0 0; 0 1 0; 0 0 1];
  expected = struct('aftercolor', 'c1- c2- c3- c1-- c2-- c3-- c1-', ...
    'beforecolor', 'c1- c1-- c2- c2-- c3- c3-- c1-', ...
    'withcolor', 'c1- c2-- c3- c1-- c2- c3-- c1-');
  methods = fieldnames(expected);
  for m = 1:numel(methods)
    f = figure('Visible', 'off');
    ax = axes(f);
    ax.ColorOrder = co;
    ax.LineStyleOrder = {'-', '--'};
    ax.LineStyleCyclingMethod = methods{m};
    hold(ax, 'on');
    looks = cell(1, 7);
    for k = 1:7
      h = plot(ax, 1:3, k * (1:3));
      looks{k} = look_of(h, co);
    end
    assert_isequal(strjoin(looks, ' '), expected.(methods{m}));
    close(f);
  end
  %---------------------------------------------------------------------------
  f = figure('Visible', 'off');
  ax = axes(f);
  ax.ColorOrder = co;
  ax.LineStyleOrder = {'-', '--'};
  ax.LineStyleCyclingMethod = 'beforecolor';
  hold(ax, 'on');
  for k = 1:4
    h(k) = plot(ax, 1:3, k * (1:3));
  end
  assert_isequal(look_of(h(3), co), 'c2-');
  ax.LineStyleCyclingMethod = 'withcolor';
  drawnow();
  assert_isequal(look_of(h(2), co), 'c2--');
  assert_isequal(look_of(h(3), co), 'c3-');
  assert_isequal(look_of(h(4), co), 'c1--');
  ax.LineStyleCyclingMethod = 'aftercolor';
  drawnow();
  assert_isequal(look_of(h(2), co), 'c2-');
  assert_isequal(look_of(h(4), co), 'c1--');
  %---------------------------------------------------------------------------
  % errorbar follows the same cycle
  cla(ax);
  ax.LineStyleCyclingMethod = 'beforecolor';
  e1 = errorbar(ax, 1:3, 1:3, ones(1, 3));
  e2 = errorbar(ax, 1:3, 2:4, ones(1, 3));
  assert_isequal(look_of(e1, co), 'c1-');
  assert_isequal(look_of(e2, co), 'c1--');
  %---------------------------------------------------------------------------
  % a value outside the three is refused
  try
    ax.LineStyleCyclingMethod = 'sometimes';
    refused = false;
  catch
    refused = true;
  end
  assert_istrue(refused);
  assert_isequal(ax.LineStyleCyclingMethod, 'beforecolor');
  close(f);
end
%=============================================================================
function s = look_of(h, co)
  [~, ci] = ismember(h.Color, co, 'rows');
  s = sprintf('c%d%s', ci, h.LineStyle);
end
%=============================================================================
