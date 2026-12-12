%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% circle: nodes on the unit circle, node 1 at angle 0
G = graph([1 2 3 4], [2 3 4 1]);
nc = layoutcoords(G, 'circle');
assert_isequal(size(nc), [4 2]);
assert_isapprox(nc(:, 1).^2 + nc(:, 2).^2, ones(4, 1), 1e-12);
assert_isapprox(nc(1, :), [1 0], 1e-12);
nc = layoutcoords(G, 'circle', 'Center', 3);
assert_isapprox(nc(3, :), [0 0], 1e-12);
%=============================================================================
% layered: one layer per level, edges going down
D = digraph([1 1 2 3], [2 3 4 4]);
[nc, ec] = layoutcoords(D, 'layered');
assert_isequal(nc(:, 2), [0; -1; -1; -2]);
assert_isequal(size(ec), [4 1]);
assert_isequal(size(ec{1}), [2 2]);
[nc, ec] = layoutcoords(D, 'layered', 'Direction', 'right');
assert_isequal(nc(:, 1), [0; 1; 1; 2]);
% long edge: routed through one intermediate point
D2 = digraph([1 2 1], [2 3 3]);
[nc, ec] = layoutcoords(D2, 'layered');
idx = findedge(D2, 1, 3);
assert_isequal(size(ec{idx}), [3 2]);
assert_isequal(ec{idx}(1, :), nc(1, :));
assert_isequal(ec{idx}(end, :), nc(3, :));
% cycles are laid out too
C = digraph([1 2 3], [2 3 1]);
nc = layoutcoords(C, 'layered');
assert_isequal(size(nc), [3 2]);
%=============================================================================
% auto: layered for a DAG, force otherwise
nc1 = layoutcoords(D);
nc2 = layoutcoords(D, 'layered');
assert_isequal(nc1, nc2);
nc1 = layoutcoords(G);
nc2 = layoutcoords(G, 'force');
assert_isequal(nc1, nc2);
%=============================================================================
% force and subspace are deterministic
assert_isequal(layoutcoords(G, 'force'), layoutcoords(G, 'force'));
nc = layoutcoords(G, 'force3');
assert_isequal(size(nc), [4 3]);
nc = layoutcoords(G, 'subspace', 'Dimension', 3);
assert_isequal(size(nc), [4 2]);
nc = layoutcoords(G, 'force', 'XStart', [0 1 1 0], 'YStart', [0 0 1 1], 'Iterations', 1);
assert_isequal(size(nc), [4 2]);
%=============================================================================
% options are checked
assert_checkerror('layoutcoords(G, ''circle'', ''Iterations'', 3)', '''Iterations'' is not a valid option for the ''circle'' layout.');
assert_checkerror('layoutcoords(G, ''bad'')', 'Layout method must be one of: auto, circle, force, layered, subspace, force3, subspace3.');
assert_checkerror('layoutcoords(G, ''force'', ''WeightEffect'', ''direct'')', 'WeightEffect requires a Weight variable in the Edges table.');
W = graph([1 2], [2 3], [1 4]);
nc = layoutcoords(W, 'force', 'WeightEffect', 'inverse');
assert_isequal(size(nc), [3 2]);
N = digraph({'a', 'b'}, {'b', 'c'});
nc = layoutcoords(N, 'layered', 'Sources', 'c');
assert_isequal(nc(3, 2), 0);
%=============================================================================
