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
mazeFigureVisible = 'off';
mazeFrameCount = 4;
mazeRows = 12;
mazeColumns = 18;
run([modulepath('graph_algorithms', 'root'), '/examples/maze_solver.m']);
% a perfect maze: a spanning tree of the grid
assert_isequal(numnodes(mazeTree), 12 * 18);
assert_isequal(numedges(mazeTree), 12 * 18 - 1);
assert_isequal(numel(conncomp(mazeTree, 'OutputForm', 'cell')), 1);
assert_isequal(mazePath(1), 1);
assert_isequal(mazePath(end), 12 * 18);
assert_isequal(numel(mazePath) - 1, mazeDistance(mazeGoal));
assert_istrue(isgraphics(mazePlot));
close(mazeFigure);
%=============================================================================
