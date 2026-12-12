%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% undirected: end nodes are oriented (s <= t), then sorted; parallel edges keep their order
[s, t, idx] = nelson.graph_algorithms.internal.sort_edges([3 1 2 2 1], [1 2 3 1 2], false);
asserts.isequal(s, [1; 1; 1; 1; 2]);
asserts.isequal(t, [2; 2; 2; 3; 3]);
asserts.isequal(idx, [2; 4; 5; 1; 3]);
%=============================================================================
% directed: no orientation
[s, t, idx] = nelson.graph_algorithms.internal.sort_edges([3 1 2 2 1], [1 2 3 1 2], true);
asserts.isequal(s, [1; 1; 2; 2; 3]);
asserts.isequal(t, [2; 2; 1; 3; 1]);
asserts.isequal(idx, [2; 5; 4; 3; 1]);
%=============================================================================
% self-loops and empty input
[s, t, idx] = nelson.graph_algorithms.internal.sort_edges([2 1], [2 1], false);
asserts.isequal([s, t, idx], [1 1 2; 2 2 1]);
[s, t, idx] = nelson.graph_algorithms.internal.sort_edges([], [], true);
asserts.isequal(size(s), [0 1]);
asserts.isequal(size(t), [0 1]);
asserts.isequal(size(idx), [0 1]);
%=============================================================================
% integer classes are accepted
[s, t] = nelson.graph_algorithms.internal.sort_edges(int32([2 1]), uint8([1 3]), true);
asserts.isequal([s, t], [1 3; 2 1]);
%=============================================================================
asserts.checkerror('nelson.graph_algorithms.internal.sort_edges([1 0], [1 2], true)', _('s must be a real numeric vector of positive integers.'));
asserts.checkerror('nelson.graph_algorithms.internal.sort_edges([1 2], [1.5 2], true)', _('t must be a real numeric vector of positive integers.'));
asserts.checkerror('nelson.graph_algorithms.internal.sort_edges([1 2], [1 2 3], true)', _('Source and target node vectors must have the same number of elements.'));
asserts.checkerror('nelson.graph_algorithms.internal.sort_edges({1}, 1, true)', _('s must be a real numeric vector of positive integers.'));
%=============================================================================
