%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
G1 = digraph([1 1 1 2 3 4], [2 3 4 4 4 1]);
G2 = digraph([3 3 3 2 1 4], [1 4 2 3 2 2]);
p = isomorphism(G1, G2);
asserts.isequal(p, [3; 1; 4; 2]);
asserts.isequal(reordernodes(G2, p).Edges, G1.Edges);
asserts.istrue(isisomorphic(G1, G2));
%=============================================================================
G1 = graph([1 1 1 2 2 3 3 4 5 5 7 7], [2 4 5 3 6 4 7 8 6 8 6 8]);
G2 = graph({'a' 'a' 'a' 'b' 'b' 'b' 'c' 'c' 'c' 'd' 'd' 'd'}, {'g' 'h' 'i' 'g' 'h' 'j' 'g' 'i' 'j' 'h' 'i' 'j'});
p = isomorphism(G1, G2);
asserts.isequal(full(adjacency(reordernodes(G2, p))), full(adjacency(G1)));
%=============================================================================
% node and edge variables
G1 = graph({'d' 'e' 'f'}, {'e' 'f' 'd'});
G1.Nodes.Color = {'blue'; 'red'; 'red'};
G2 = graph({'a' 'b' 'c'}, {'b' 'c' 'a'});
G2.Nodes.Color = {'red'; 'red'; 'blue'};
asserts.isequal(isomorphism(G1, G2), [1; 2; 3]);
asserts.isequal(isomorphism(G1, G2, 'NodeVariables', 'Color'), [3; 1; 2]);
G1.Edges.Weight = [1; 2; 3];
G2.Edges.Weight = [3; 1; 2];
[p, edgeperm] = isomorphism(G1, G2, 'EdgeVariables', 'Weight');
% edgeperm indexes the edges of G2 reordered by p
H = reordernodes(G2, p);
asserts.isequal(H.Edges.Weight(edgeperm), G1.Edges.Weight);
asserts.isequal(isempty(isomorphism(G1, G2, 'EdgeVariables', 'Weight', 'NodeVariables', 'Color')), false);
%=============================================================================
% not isomorphic
asserts.isequal(isomorphism(graph([1 2], [2 3]), graph([1 2 3], [2 3 1])), []);
asserts.isequal(isisomorphic(graph([1 2 3], [2 3 4]), graph([1 1 1], [2 3 4])), false);
asserts.checkerror('isisomorphic(graph([1 2], [2 3]), digraph([1 2], [2 3]))', ...
  _('Both graphs must be of the same type.'));
asserts.istrue(isisomorphic(graph(), graph()));
% multigraph and self-loops
asserts.istrue(isisomorphic(graph([1 1 2], [2 2 2]), graph([2 2 1], [1 1 1])));
asserts.isequal(isisomorphic(graph([1 1 2], [2 2 2]), graph([1 2 2], [2 1 1])), false);
%=============================================================================
% random relabelings
for k = 1:20
  G = graph(sprand(15, 15, 0.2) + sprand(15, 15, 0.2)', 'upper', 'omitselfloops');
  perm = randperm(15);
  H = reordernodes(G, perm);
  p = isomorphism(G, H);
  asserts.isequal(reordernodes(H, p).Edges.EndNodes, G.Edges.EndNodes);
end
%=============================================================================
