%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
G = graph([1 1 2], [2 3 3], [4 5 6]);
asserts.isequal(full(adjacency(G)), [0 1 1; 1 0 1; 1 1 0]);
asserts.isequal(full(adjacency(G, 'weighted')), [0 4 5; 4 0 6; 5 6 0]);
asserts.isequal(full(adjacency(G, [1 2 3])), [0 1 2; 1 0 3; 2 3 0]);
asserts.istrue(issparse(adjacency(G)));
asserts.isequal(full(incidence(G)), [-1 -1 0; 1 0 -1; 0 1 1]);
asserts.isequal(full(laplacian(G)), [2 -1 -1; -1 2 -1; -1 -1 2]);
%=============================================================================
% self-loop: once on the diagonal
G = graph([1 1], [1 2]);
asserts.isequal(full(adjacency(G)), [1 1; 1 0]);
asserts.checkerror('incidence(G)', _('Incidence matrix is not defined for graphs with self-loops.'));
%=============================================================================
D = digraph([1 2 2], [2 1 3]);
asserts.isequal(full(adjacency(D)), [0 1 0; 1 0 1; 0 0 0]);
asserts.isequal(full(incidence(D)), [-1 1 0; 1 -1 -1; 0 0 1]);
%=============================================================================
