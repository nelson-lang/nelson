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
% The RAxis and ThetaAxis of a polar axes carry a text label, empty until given.
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
pax = polaraxes(f);
polarplot(pax, linspace(0, 2*pi, 50), 1 + 0.5*sin(3*linspace(0, 2*pi, 50)));
R = pax.RAxis.Label;
T = pax.ThetaAxis.Label;
assert_istrue(isgraphics(R, 'text'));
assert_istrue(isgraphics(T, 'text'));
assert_isequal(R.String, '');
assert_isequal(T.String, '');
assert_isequal(R.FontSize, 12);
assert_isequal(T.FontSize, 12);
pax.RAxis.Label.String = 'Radius';
pax.ThetaAxis.Label.String = 'Angle';
drawnow();
assert_isequal(pax.RAxis.Label.String, 'Radius');
assert_isequal(pax.ThetaAxis.Label.String, 'Angle');
%=============================================================================
% Offsets in pixels from the centre of the disc, as the reference places them.
pp = getpixelposition(pax);
scale = min(pp(3), pp(4)) / 2 / pax.RLim(2);
% the theta label stands past the theta tick labels where theta is zero, upright
assert_isequal(T.Rotation, 90);
assert_isequal(T.VerticalAlignment, 'top');
assert_isequal(T.HorizontalAlignment, 'center');
assert_isapprox(T.Position(1) * scale, 1.82653 * scale, 0, 1.5);
assert_isapprox(T.Position(2) * scale, 0, 0, 1e-9);
% the r label stands beside the nearly vertical radial axis, at its middle
assert_isequal(R.Rotation, 90);
assert_isequal(R.VerticalAlignment, 'top');
assert_isapprox(R.Position(1) * scale, 28.28, 0, 1.5);
assert_isapprox(R.Position(2) * scale, 84.28, 0, 1.5);
%=============================================================================
% Away from the vertical, the r label lies level, across the horizontal through the centre.
locations = [30, 120, 210, 300, 90, 0];
expected = {[74.11, -21.62, 0], [-42.79, 21.62, 0], [-74.11, -21.62, 0], ...
  [42.79, 21.62, 0], [-28.28, 85.58, 90], [85.58, -192.77, 0]};
alignments = {'top', 'bottom', 'top', 'bottom', 'bottom', 'top'};
for k = 1:numel(locations)
  pax.RAxisLocation = locations(k);
  drawnow();
  R = pax.RAxis.Label;
  assert_isapprox(R.Position(1:2) * scale, expected{k}(1:2), 0, 1.5);
  assert_isequal(R.Rotation, expected{k}(3));
  assert_isequal(R.VerticalAlignment, alignments{k});
end
%=============================================================================
% Theta zero at the top or bottom: the theta label lies level above or below the disc.
pax.ThetaZeroLocation = 'top';
drawnow();
T = pax.ThetaAxis.Label;
assert_isequal(T.Rotation, 0);
assert_isequal(T.VerticalAlignment, 'bottom');
assert_isapprox(T.Position(2) * scale - 1.5 * scale, 22.14, 0, 1.5);
pax.ThetaZeroLocation = 'bottom';
drawnow();
T = pax.ThetaAxis.Label;
assert_isequal(T.VerticalAlignment, 'top');
assert_isapprox(-T.Position(2) * scale - 1.5 * scale, 21.62, 0, 1.5);
pax.ThetaZeroLocation = 'left';
drawnow();
T = pax.ThetaAxis.Label;
assert_isequal(T.Rotation, 90);
assert_isequal(T.VerticalAlignment, 'bottom');
assert_isapprox(-T.Position(1) * scale - 1.5 * scale, 37.26, 0, 1.5);
%=============================================================================
% The labels follow the font of the axes: 1.2 times its size, further from the disc.
pax.ThetaZeroLocation = 'right';
pax.RAxisLocation = 80;
pax.FontSize = 14;
drawnow();
assert_isapprox(pax.RAxis.Label.FontSize, 16.8, 1e-12);
assert_isapprox(pax.ThetaAxis.Label.FontSize, 16.8, 1e-12);
assert_isapprox(pax.ThetaAxis.Label.Position(1) * scale - 1.5 * scale, 49.30, 0, 1.5);
assert_isapprox(pax.RAxis.Label.Position(1) * scale, 36.33, 0, 1.5);
%=============================================================================
% A rotation or position given to a label is kept.
pax.RAxis.Label.Rotation = 0;
pax.RAxis.Label.Position = [0.5 0.5 0];
pax.RAxisLocation = 30;
drawnow();
assert_isequal(pax.RAxis.Label.Rotation, 0);
assert_isequal(pax.RAxis.Label.Position, [0.5 0.5 0]);
%=============================================================================
% The labels leave the layout of the axes as it is.
f2 = figure('Visible', 'off', 'Position', [100 100 560 420]);
pax2 = polaraxes(f2);
polarplot(pax2, linspace(0, 2*pi, 50), 1 + 0.5*sin(3*linspace(0, 2*pi, 50)));
drawnow();
before = pax2.Position;
pax2.RAxis.Label.String = 'Radius';
pax2.ThetaAxis.Label.String = 'Angle';
drawnow();
assert_isapprox(pax2.Position, before, 1e-12);
close(f2);
close(f);
%=============================================================================
