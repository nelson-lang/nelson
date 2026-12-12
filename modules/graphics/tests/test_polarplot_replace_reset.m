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
% Without hold on, a polar plot resets every property of the polar axes but its place, even
% when the axes holds no data yet (reference).
f = figure('Visible', 'off');
p = polaraxes(f);
p.FontSize = 14;
p.GridAlpha = 0.5;
p.ThetaColor = [1 0 0];
p.RColor = [0 0 1];
p.ThetaDir = 'clockwise';
p.ThetaZeroLocation = 'top';
p.RLim = [0 3];
p.ThetaLim = [0 180];
p.LineWidth = 2;
p.Tag = 'mytag';
p.ThetaTickLabel = {'a', 'b'};
p.TitleFontSizeMultiplier = 1.5;
p.RAxisLocation = 30;
p.Position = [0.1 0.1 0.5 0.5];
polarplot(p, 0:0.1:6, (0:0.1:6) / 6);
assert_isequal(p.FontSize, 10);
assert_isapprox(p.GridAlpha, 0.15, 1e-12);
assert_isapprox(p.ThetaColor, [33 33 33] / 255, 1e-12);
assert_isapprox(p.RColor, [33 33 33] / 255, 1e-12);
assert_isequal(char(p.ThetaDir), 'counterclockwise');
assert_isequal(char(p.ThetaZeroLocation), 'right');
assert_isequal(char(p.RLimMode), 'auto');
assert_isequal(p.ThetaLim, [0 360]);
assert_isequal(p.LineWidth, 0.5);
assert_isequal(p.Tag, '');
assert_isequal(char(p.ThetaTickLabelMode), 'auto');
assert_isequal(p.TitleFontSizeMultiplier, 1.1);
assert_isequal(p.RAxisLocation, 80);
% the place stays
assert_isapprox(p.Position, [0.1 0.1 0.5 0.5], 1e-12);
assert_isequal(char(p.Units), 'normalized');
close(f);
%=============================================================================
% The other polar plots reset it too.
fns = {@(p) polarscatter(p, [0 1 2], [1 2 3]), @(p) polarhistogram(p, [0.1 0.5 1 2]), ...
  @(p) polarbubblechart(p, [0 1 2], [1 2 3], [1 2 3]), @(p) compassplot(p, [1 2], [2 1])};
for k = 1:numel(fns)
  f = figure('Visible', 'off');
  p = polaraxes(f);
  p.FontSize = 14;
  p.ThetaDir = 'clockwise';
  fns{k}(p);
  assert_isequal(p.FontSize, 10);
  assert_isequal(char(p.ThetaDir), 'counterclockwise');
  close(f);
end
%=============================================================================
% hold on keeps the properties.
f = figure('Visible', 'off');
p = polaraxes(f);
p.FontSize = 14;
p.ThetaDir = 'clockwise';
hold(p, 'on');
polarplot(p, 0:0.1:6, (0:0.1:6) / 6);
assert_isequal(p.FontSize, 14);
assert_isequal(char(p.ThetaDir), 'clockwise');
close(f);
%=============================================================================
% reset on a polar axes resets the polar properties too.
f = figure('Visible', 'off');
p = polaraxes(f);
p.ThetaColor = [1 0 0];
p.ThetaLim = [0 90];
p.ThetaDir = 'clockwise';
reset(p);
assert_isapprox(p.ThetaColor, [33 33 33] / 255, 1e-12);
assert_isequal(p.ThetaLim, [0 360]);
assert_isequal(char(p.ThetaLimMode), 'auto');
assert_isequal(char(p.ThetaDir), 'counterclockwise');
close(f);
%=============================================================================
