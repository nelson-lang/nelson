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
% ColorScaling and automatic ColorLimits (values of the reference).
%=============================================================================
f = figure('Visible', 'off');
h = heatmap(f, magic(3));
assert_isequal(h.ColorLimits, [1 9]);
assert_isequal(get(h, 'ColorLimitsMode'), 'auto');
h.ColorScaling = 'scaledcolumns';
assert_isequal(h.ColorScaling, 'scaledcolumns');
assert_isequal(h.ColorLimits, [0 1]);
assert_isequal(get(h, 'ColorLimitsMode'), 'auto');
% the source data is kept, only the colors are scaled
assert_isequal(h.ColorDisplayData, magic(3));
% limits given by the user stay through later scalings
h.ColorLimits = [0 0.5];
assert_isequal(get(h, 'ColorLimitsMode'), 'manual');
h.ColorScaling = 'scaled';
assert_isequal(h.ColorLimits, [0 0.5]);
h.ColorScaling = 'log';
assert_isequal(h.ColorLimits, [0 0.5]);
delete(f);
%=============================================================================
f = figure('Visible', 'off');
h = heatmap(f, [1 -1; 0 4]);
h.ColorScaling = 'log';
assert_isapprox(h.ColorLimits, [0 log(4)], 1e-12);
delete(f);
%=============================================================================
f = figure('Visible', 'off');
h = heatmap(f, [1 2; 3 5]);
h.ColorScaling = 'scaledrows';
assert_isequal(h.ColorLimits, [0 1]);
h.ColorScaling = 'scaledcolumns';
assert_isequal(h.ColorLimits, [0 1]);
delete(f);
%=============================================================================
% limits given at construction keep their mode
f = figure('Visible', 'off');
h = heatmap(f, magic(3), 'ColorLimits', [2 5]);
assert_isequal(h.ColorLimits, [2 5]);
assert_isequal(get(h, 'ColorLimitsMode'), 'manual');
delete(f);
%=============================================================================
