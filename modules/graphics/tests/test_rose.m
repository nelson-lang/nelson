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
data = [0.1 0.2 1 2 3 4 5 6 0.5 0.5];
[t, r] = rose(data, 4);
asserts.isapprox(t, [0 0 1 0 0 1 2 0 0 2 3 0 0 3 4 0] * pi / 2, 1e-12);
asserts.isequal(r, [0 5 5 0 0 2 2 0 0 1 1 0 0 2 2 0]);
% angles are taken modulo 2*pi
[~, r] = rose([-1 7 0 2 * pi], 4);
asserts.isequal(r(2:4:end), [3 0 0 1]);
% sectors centred on the given angles
[t, r] = rose([0.1 0.2 1 2 3], [0.5 2]);
asserts.isapprox(t, [0 1.25 1.25 + pi 0 0 1.25 + pi 1.25 + 2 * pi 0], 1e-12);
asserts.isequal(r, [0 2 2 0 0 3 3 0]);
[t, r] = rose([0.1 0.2 1 2 3], [2 0.5 4]);
asserts.isapprox(t(2:4:end), [1.25 3 (4 + 0.5 + 2 * pi) / 2], 1e-12);
asserts.isequal(r(2:4:end), [1 1 3]);
% 20 sectors by default
[t, r] = rose(data);
asserts.isequal(numel(t), 80);
asserts.isequal(sum(r(2:4:end)), numel(data));
%=============================================================================
f = figure('Visible', 'off');
h = rose(data);
asserts.isequal(h.Type, 'line');
asserts.isequal(numel(h.XData), 80);
asserts.isapprox(h.XData(1:3), [0 2 2 * cos(pi / 10)], 1e-12);
asserts.istrue(strcmp(get(gca(), 'Visible'), 'off'));
asserts.isequal(numel(get(gca(), 'Children')), 1);
h = rose(gca(), [1 2 3], 3);
asserts.isequal(numel(h.XData), 12);
close(f);
%=============================================================================
assert_checkerror('rose(''a'')', 'Input arguments must be numeric.', 'Nelson:rose:nonNumericInput');
assert_checkerror('rose([0.1 0.2; 1 2])', 'Theta must be a vector.', 'Nelson:rose:notVector');
assert_checkerror('rose([1 2], 0)', 'The number of bins must be a positive integer.', 'Nelson:rose:invalidBins');
%=============================================================================
