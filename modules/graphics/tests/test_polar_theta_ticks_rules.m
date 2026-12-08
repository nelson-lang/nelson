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
% Automatic theta ticks: multiples of the largest step (30, 15, 10, 5 degrees...)
% giving at least four ticks; a span wider than a full turn is drawn as one
% turn from its start; on a full turn the label of one of the two ticks at the
% same angle is dropped.
%=============================================================================
function test_polar_theta_ticks_rules()
  cases = {[10 100], [15 30 45 60 75 90]; [0 100], [0 30 60 90]; ...
    [-45 45], -45:15:45; [5 200], 30:30:180; [0 20], 0:5:20; [0 50], 0:15:45; ...
    [-400 -40], -390:30:-60; [10 370], 30:30:360; [0 720], 0:30:360; [90 600], 90:30:450};
  for k = 1:size(cases, 1)
    pax = newPolarAxes();
    pax.ThetaLim = cases{k, 1};
    drawnow();
    assert_isequal(pax.ThetaTick, cases{k, 2});
    % the limits given are kept
    assert_isequal(pax.ThetaLim, cases{k, 1});
    delete(pax.Parent);
  end
  % radians: the same steps, in radians
  pax = newPolarAxes();
  pax.ThetaAxisUnits = 'radians';
  pax.ThetaLim = [0.1 2];
  drawnow();
  assert_isapprox(pax.ThetaTick, (15:15:105) * pi / 180, 1e-12);
  delete(pax.Parent);
  % full turn: the first label goes when 0 is strictly inside the limits
  labels = {[-30 330], '0', '330'; [-90 270], '-60', '270'; [-180 180], '-150', '180'; ...
    [0 360], '0', '330'; [-360 0], '-360', '-30'; [90 450], '90', '420'};
  for k = 1:size(labels, 1)
    pax = newPolarAxes();
    pax.ThetaLim = labels{k, 1};
    drawnow();
    tickLabels = pax.ThetaTickLabel;
    assert_isequal(numel(tickLabels), numel(pax.ThetaTick) - 1);
    assert_isequal(strrep(tickLabels{1}, char(176), ''), labels{k, 2});
    assert_isequal(strrep(tickLabels{end}, char(176), ''), labels{k, 3});
    delete(pax.Parent);
  end
end
%=============================================================================
function pax = newPolarAxes()
  f = figure('Visible', 'off');
  pax = polaraxes(f);
  polarplot(pax, 1:10);
end
%=============================================================================
