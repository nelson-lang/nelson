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
% ThetaAxis and RAxis of a polar axes view the drawn grid, and an edit through
% them reaches the polar axes.
%=============================================================================
gray = [33 33 33] / 255;
f = figure('Visible', 'off');
pa = polaraxes(f);
drawnow();
t = pa.ThetaAxis;
r = pa.RAxis;
assert_isequal(t.Limits, [0 360]);
assert_isequal(t.TickValues, 0:30:360);
assert_isequal(t.TickLabelFormat, ['%g' char(176)]);
assert_isequal(numel(t.TickLabels), 12);
assert_istrue(max(abs(t.Color - gray)) < 1e-3);
assert_isequal(t.TickLength, [0 0]);
assert_isequal(r.Limits, [0 1]);
assert_istrue(max(abs(r.TickValues - (0:0.2:1))) < 1e-12);
assert_isequal(r.TickLabels', {'0', '0.2', '0.4', '0.6', '0.8', '1'});
assert_istrue(max(abs(r.Color - gray)) < 1e-3);
assert_isequal(r.TickLength, [0 0]);
%=============================================================================
% edits through the rulers
t.Limits = [0 180];
drawnow();
assert_isequal(pa.ThetaLim, [0 180]);
assert_isequal(pa.ThetaLimMode, 'manual');
r.TickValues = [0 0.5 1];
drawnow();
assert_isequal(pa.RTick, [0 0.5 1]);
assert_isequal(pa.RTickMode, 'manual');
assert_isequal(r.TickLabels', {'0', '0.5', '1'});
r.Color = [1 0 0];
drawnow();
assert_isequal(pa.RColor, [1 0 0]);
assert_isequal(pa.RColorMode, 'manual');
%=============================================================================
% radians: theta labels in fractions of pi, without a degree sign
pa.ThetaAxisUnits = 'radians';
drawnow();
assert_isequal(t.TickLabelFormat, '%g');
assert_isequal(t.TickLabels{2}, '\pi/6');
delete(f);
%=============================================================================
