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
% Ruler properties, their defaults and their links with the axes. Expected
% values come from the reference.
%=============================================================================
gray = [33 33 33] / 255;
f = figure('Visible', 'off');
ax = axes(f);
%=============================================================================
% Exponent (numeric rulers)
plot(ax, 1:3, [1e5 2e5 3e5]);
drawnow();
r = ax.YAxis;
assert_isequal(double(r.Exponent), 5);
assert_isequal(r.ExponentMode, 'auto');
assert_isequal(char(r.TickLabels(1)), '1');
r.Exponent = 3;
drawnow();
assert_isequal(r.ExponentMode, 'manual');
assert_isequal(char(r.TickLabels(1)), '100');
%=============================================================================
% defaults of a numeric ruler
cla(ax);
plot(ax, 0:10, 0:10);
drawnow();
x = ax.XAxis;
assert_isequal(x.TickLabelFormat, '%g');
assert_isequal(x.TickLabelRotation, 0);
assert_isequal(x.TickLabelRotationMode, 'auto');
assert_istrue(max(abs(x.TickLabelColor - gray)) < 1e-3);
assert_isequal(char(x.MinorTick), 'off');
assert_isequal(x.MinorTickValuesMode, 'auto');
assert_isequal(x.TickDirectionMode, 'auto');
assert_isequal(x.TickLabelInterpreter, 'tex');
assert_isequal(x.LabelHorizontalAlignment, 'center');
assert_isequal(char(x.FontSmoothing), 'on');
assert_isequal(x.LimitsChangedFcn, '');
assert_isequal(x.HandleVisibility, 'off');
%=============================================================================
% links ruler <-> axes
ax.XTick = 0:10;
x.MinorTick = 'on';
assert_isequal(char(ax.XMinorTick), 'on');
mv = x.MinorTickValues;
assert_isequal(numel(mv), 40);
assert_istrue(max(abs(mv(1:4) - [0.2 0.4 0.6 0.8])) < 1e-12);
x.TickLabelRotation = 45;
assert_isequal(ax.XTickLabelRotation, 45);
assert_isequal(x.TickLabelRotationMode, 'manual');
x.TickDirection = 'both';
assert_isequal(x.TickDirection, 'both');
assert_isequal(x.TickDirectionMode, 'manual');
assert_isequal(ax.TickDir, 'in');
x.TickLabelColor = [1 0 0];
assert_istrue(max(abs(x.Color - gray)) < 1e-3);
x.TickLabelInterpreter = 'latex';
assert_isequal(ax.YAxis.TickLabelInterpreter, 'tex');
x.LabelHorizontalAlignment = 'left';
assert_isequal(x.LabelHorizontalAlignment, 'left');
%=============================================================================
% datetime ruler
cla(ax);
plot(ax, datetime(2020, 1, 1:3), 1:3);
drawnow();
d = ax.XAxis;
assert_isequal(d.TickLabelFormat, 'MMM dd, HH:mm');
assert_isequal(d.TickValuesMode, 'auto');
assert_isequal(d.TickLabelsMode, 'auto');
assert_isequal(d.TickLabelFormatMode, 'auto');
assert_isequal(d.SecondaryLabelFormatMode, 'auto');
assert_isequal(char(d.TickLabels(1)), 'Jan 01, 00:00');
assert_isequal(d.ReferenceDate, datetime(2020, 1, 1));
%=============================================================================
% categorical ruler
cla(ax);
bar(ax, categorical({'a', 'b'}), [1 2]);
drawnow();
c = ax.XAxis;
assert_istrue(~isempty(strfind(class(c), 'CategoricalRuler')));
assert_isequal(cellstr(c.Categories(:))', {'a', 'b'});
assert_isequal(c.TickValuesMode, 'auto');
assert_isequal(c.TickLabelsMode, 'auto');
delete(f);
%=============================================================================
% polar rulers follow the drawn grid
f = figure('Visible', 'off');
pa = polaraxes(f);
drawnow();
assert_isequal(pa.ThetaAxis.Limits, [0 360]);
assert_isequal(pa.ThetaAxis.TickValues, 0:30:360);
assert_isequal(pa.ThetaAxis.TickLabelFormat, ['%g' char(176)]);
assert_istrue(max(abs(pa.ThetaAxis.Color - gray)) < 1e-3);
assert_isequal(pa.ThetaAxis.TickLength, [0 0]);
assert_istrue(max(abs(pa.RAxis.TickValues - (0:0.2:1))) < 1e-12);
assert_isequal(numel(pa.RAxis.TickLabels), 6);
assert_istrue(max(abs(pa.RAxis.Color - gray)) < 1e-3);
assert_isequal(pa.RAxis.TickLength, [0 0]);
delete(f);
%=============================================================================
