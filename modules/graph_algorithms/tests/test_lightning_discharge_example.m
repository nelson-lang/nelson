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
lightningFigureVisible = 'off';
lightningFrameCount = 3;
lightningRows = 30;
lightningColumns = 40;
run([modulepath('graph_algorithms', 'root'), '/examples/lightning_discharge.m']);
% every cell feeds itself; the root feeds the whole grid
assert_isequal(lightningCurrent(lightningStart), 30 * 40);
assert_isequal(numedges(lightningTree), 30 * 40 - 1);
assert_isequal(lightningBolt(1), lightningStart);
assert_istrue(mod(lightningBolt(end), 30) == 0);
assert_istrue(numedges(lightningBranches) > 0);
close(lightningFigure);
%=============================================================================
