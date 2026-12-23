%=============================================================================

% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================

% This file is part of Nelson.
%=============================================================================

% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================

% margins of a loop with three real poles
S = allmargin(tf(4, [1 3 3 1]));
asserts.isapprox(S.GainMargin, 2, 1e-6);
asserts.isapprox(S.GMFrequency, sqrt(3), 1e-6);
asserts.isequal(numel(S.PhaseMargin), 1);
asserts.isapprox(S.DelayMargin, S.PhaseMargin * pi / 180 / S.PMFrequency, 1e-6);
asserts.isequal(S.Stable, 1);
%=============================================================================
S = allmargin(tf(10, [1 3 3 1]));
asserts.isapprox(S.GainMargin, 0.8, 1e-6);
asserts.isequal(S.Stable, 0);
%=============================================================================
% response data
w = logspace(-1, 2, 500);
[mag, phase] = bode(tf(4, [1 3 3 1]), w);
S = allmargin(mag, phase, w);
asserts.isapprox(S.GainMargin, 2, 1e-2);
%=============================================================================
% array of models
S = allmargin(stack(1, tf(4, [1 3 3 1]), tf(8, [1 3 3 1])));
asserts.isequal(size(S), [2 1]);
asserts.isapprox(S(2).GainMargin, 1, 1e-6);
%=============================================================================
% pole at 1 and zero at 10 rad/s on the imaginary axis
S = allmargin(tf([1 0 100], [1 1 1 1]));
asserts.isapprox(S.GMFrequency, [1 10], 1e-6);
asserts.isequal(S.GainMargin, [0 Inf]);
%=============================================================================
