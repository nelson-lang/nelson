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
% With ColorScaling 'log', the colors stand for log(value): ColorLimits are in
% natural log and the colorbar shows the powers of ten at their place.
%=============================================================================
f = figure('Visible', 'off');
h = heatmap(f, magic(4) .^ 2, 'ColorScaling', 'log');
drawnow();
assert_isapprox(h.ColorLimits, [0 log(256)], 1e-10);
state = h.UserData;
cb = state.Colorbar;
assert_isapprox(cb.Ticks, [0 1 2] * log(10), 1e-12);
assert_isequal(cb.TickLabels(:)', {'10^{0}', '10^{1}', '10^{2}'});
assert_isequal(cb.TickLabelInterpreter, 'tex');
%=============================================================================
% back to linear scaling: automatic ticks again
h.ColorScaling = 'scaled';
drawnow();
state = h.UserData;
assert_isequal(state.Colorbar.TickLabelInterpreter, 'tex');
assert_istrue(numel(state.Colorbar.Ticks) > 3);
assert_isequal(h.ColorLimits, [1 256]);
close(f);
%=============================================================================
