%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
A = ones(4) - diag([1 1 1 1]);
G = digraph(A ~= 0);
asserts.isequal(class(G), 'digraph');
asserts.isequal(G.Edges.EndNodes, [1 2; 1 3; 1 4; 2 1; 2 3; 2 4; 3 1; 3 2; 3 4; 4 1; 4 2; 4 3]);
asserts.isequal(size(G.Edges), [12 1]);
%=============================================================================
G = digraph([3 1 2 2], [1 2 3 1], [1 2 3 4]);
asserts.isequal(G.Edges.EndNodes, [1 2; 2 1; 2 3; 3 1]);
asserts.isequal(G.Edges.Weight, [2; 4; 3; 1]);
%=============================================================================
% non-symmetric adjacency is allowed
G = digraph([0 5; 0 0]);
asserts.isequal(G.Edges.EndNodes, [1 2]);
asserts.isequal(G.Edges.Weight, 5);
asserts.checkerror('digraph([0 1; 1 0], ''upper'')', _('The upper and lower options are only valid for graph.'));
%=============================================================================
s = {'BOS' 'NYC' 'NYC' 'NYC' 'LAX'};
t = {'NYC' 'LAX' 'BOS' 'DCA' 'NYC'};
G = digraph(s, t);
asserts.isequal(G.Nodes.Name, {'BOS'; 'NYC'; 'LAX'; 'DCA'});
asserts.isequal(G.Edges.EndNodes, {'BOS', 'NYC'; 'NYC', 'BOS'; 'NYC', 'LAX'; 'NYC', 'DCA'; 'LAX', 'NYC'});
%=============================================================================
% self-loops and multigraph
G = digraph([1 1 1], [1 2 2]);
asserts.isequal(G.Edges.EndNodes, [1 1; 1 2; 1 2]);
asserts.istrue(ismultigraph(G));
asserts.isfalse(ismultigraph(digraph([1 2], [2 1])));
%=============================================================================
