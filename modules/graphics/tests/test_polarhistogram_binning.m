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
% Polar bins span the quarter-turn envelope of the angles: Scott's width sets
% their count, a requested count, width or edges replace it.
pa = polaraxes(figure('Visible', 'off'));
th = mod((1:100)' * 2.399, 2 * pi);
%=============================================================================
p = polarhistogram(pa, th);
asserts.isequal(p.NumBins, 5);
asserts.isapprox(p.BinLimits, [0 2 * pi], 1e-12);
asserts.isequal(char(p.BinLimitsMode), 'auto');
asserts.isequal(char(p.BinMethod), 'auto');
asserts.isapprox(p.BinEdges, linspace(0, 2 * pi, 6), 1e-12);
%=============================================================================
p = polarhistogram(pa, th(1:10));
asserts.isapprox(p.BinEdges, linspace(0, 2 * pi, 4), 1e-12);
p = polarhistogram(pa, th(1:30));
asserts.isapprox(p.BinEdges, linspace(0, 2 * pi, 5), 1e-12);
%=============================================================================
p = polarhistogram(pa, th * 0.3);
asserts.isapprox(p.BinEdges, linspace(0, 3 * pi / 4, 7), 1e-12);
p = polarhistogram(pa, th - pi);
asserts.isapprox(p.BinEdges, linspace(-pi, pi, 6), 1e-12);
asserts.isapprox(p.BinLimits, [-pi pi], 1e-12);
%=============================================================================
p = polarhistogram(pa, th, 4);
asserts.isapprox(p.BinEdges, linspace(0, 2 * pi, 5), 1e-12);
p = polarhistogram(pa, th(1:10) * 0.3, 4);
asserts.isapprox(p.BinEdges, linspace(0, 3 * pi / 4, 5), 1e-12);
%=============================================================================
p = polarhistogram(pa, th);
p.BinWidth = 3.514;
asserts.isapprox(p.BinEdges, [0 3.514 2 * pi], 1e-12);
asserts.isequal(char(p.BinMethod), 'manual');
p = polarhistogram(pa, th);
p.NumBins = 11;
asserts.isapprox(p.BinEdges, linspace(0, 2 * pi, 12), 1e-12);
%=============================================================================
% the sectors follow the new bins
p = polarhistogram(pa, th);
state = p.UserData;
asserts.isequal(numel(state.Patches), 5);
p.NumBins = 11;
state = p.UserData;
asserts.isequal(numel(state.Patches), 11);
asserts.isequal(state.Values, p.Values);
p.DisplayStyle = 'stairs';
state = p.UserData;
asserts.isequal(numel(state.Patches), 1);
asserts.isequal(char(state.Patches(1).FaceColor), 'none');
%=============================================================================
