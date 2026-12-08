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
% parallelplot and bubblecloud lay their Position in OuterPosition with the
% 'loose' margins, each margin no larger than 400/3 pixels; the axes they draw
% in follows the chart Position.
%=============================================================================
function test_chart_loose_margin_cap()
  makers = {@(f) parallelplot(f, magic(4)), @(f) bubblecloud(f, [1 2 3])};
  for m = 1:numel(makers)
    checkChart(makers{m});
  end
end
%=============================================================================
function checkChart(maker)
  % margins capped on a wide figure, fractions on a small one
  f = figure('Visible', 'off', 'Position', [100 100 1074 647]);
  h = maker(f);
  drawnow();
  assert_isapprox(h.Position, [0.12415 0.11 0.78085 0.815], 1e-4);
  assert_isequal(h.InnerPosition, h.Position);
  assert_isequal(hostedAxes(h).Position, h.Position);
  f.Position = [100 100 560 420];
  drawnow();
  assert_isapprox(h.Position, [0.13 0.11 0.775 0.815], 1e-4);
  f.Position = [50 50 1600 900];
  drawnow();
  assert_isapprox(h.Position, [0.083333 0.11 0.83333 0.815], 1e-4);
  assert_isequal(hostedAxes(h).Position, h.Position);
  delete(f);
  % a given Position stays, the outer box is laid around it
  f = figure('Visible', 'off', 'Position', [100 100 560 420]);
  h = maker(f);
  drawnow();
  h.Position = [0.2 0.2 0.5 0.5];
  drawnow();
  assert_isequal(h.PositionConstraint, 'innerposition');
  assert_isapprox(h.OuterPosition([1 3]), [0.11613 0.64516], 1e-4);
  assert_isequal(hostedAxes(h).Position, [0.2 0.2 0.5 0.5]);
  f.Position = [100 100 1300 800];
  drawnow();
  assert_isapprox(h.Position, [0.2 0.2 0.5 0.5], 1e-12);
  % a given OuterPosition lays the Position again
  h.OuterPosition = [0 0 1 1];
  drawnow();
  assert_isequal(h.PositionConstraint, 'outerposition');
  assert_isapprox(h.Position, [0.102564 0.11 0.802436 0.815], 1e-4);
  delete(f);
end
%=============================================================================
function ax = hostedAxes(h)
  if isgraphics(h, 'parallelplot')
    state = h.UserData;
    ax = state.Axes;
  elseif isgraphics(h.Parent, 'axes')
    ax = h.Parent;
  else
    ax = findobj(h.Children, 'flat', 'Type', 'axes');
  end
end
%=============================================================================
