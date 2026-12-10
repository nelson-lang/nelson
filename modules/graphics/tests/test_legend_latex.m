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
% A legend with the 'latex' interpreter sets its entries with the math layout:
% the box is as large as the reference makes it.
%=============================================================================
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
plot(1:10, (1:10).^2, 1:10, sqrt(1:10) * 10);
l = legend({'$x^2$', '$\sqrt{x}$'}, 'Interpreter', 'latex', 'FontSize', 14);
asserts.isapprox(l.Position, [0.7385 0.7602 0.1479 0.1406], 0, 2e-3);
% text outside math is set in the serif font too
l = legend({'xx', 'yy'}, 'Interpreter', 'latex', 'FontSize', 14);
asserts.isapprox(l.Position, [0.7546 0.7816 0.1318 0.1192], 0, 4e-3);
l = legend({'$x$', '$y$'}, 'Interpreter', 'latex', 'FontSize', 14);
asserts.isapprox(l.Position, [0.7710 0.7816 0.1153 0.1192], 0, 2e-3);
%=============================================================================
% Entries the interpreter cannot read are measured as they are.
l.String = {'$\mathbb{R}$', '$\mathbb{C}$'};
p = l.Position;
l2 = legend({'$\mathbb{R}$', '$\mathbb{C}$'}, 'Interpreter', 'none', 'FontSize', 14);
asserts.isapprox(l2.Position, p, 0, 1e-6);
%=============================================================================
