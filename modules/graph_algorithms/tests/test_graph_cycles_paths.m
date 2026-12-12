%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% biconncomp
s = [1 1 2 2 3 4 4 5 6 6 7 7 8];
t = [2 3 3 4 4 5 7 6 7 10 8 9 9];
G = graph(s, t);
[bins, iC] = biconncomp(G);
asserts.isequal(bins, [4 4 4 4 4 3 3 3 3 2 1 1 1]);
asserts.isequal(iC, [4 6 7]);
B = biconncomp(G, 'OutputForm', 'cell');
asserts.isequal(B, {[7 8 9], [6 10], [4 5 6 7], [1 2 3 4]});
asserts.isequal(biconncomp(graph([1 1], [1 2])), [0 1]);
%=============================================================================
% bctree
[tree, ind] = bctree(G);
asserts.isequal(numnodes(tree), 7);
asserts.isequal(numedges(tree), 6);
asserts.isequal(tree.Nodes.IsComponent, [true; true; true; true; false; false; false]);
asserts.isequal(tree.Nodes.ComponentIndex, [1; 2; 3; 4; 0; 0; 0]);
asserts.isequal(tree.Nodes.CutVertexIndex, [0; 0; 0; 0; 4; 6; 7]);
asserts.isequal(ind, [4 4 4 5 3 6 7 1 1 2]);
asserts.isequal(tree.Edges.EndNodes, [1 7; 2 6; 3 5; 3 6; 3 7; 4 5]);
%=============================================================================
% cyclebasis
G = graph([1 1 2 2 3 4 4 5 5 6 7 8], [2 4 3 5 6 5 7 6 8 9 8 9]);
asserts.isequal(cyclebasis(G), {[1 2 5 4]; [2 3 6 5]; [4 5 8 7]; [5 6 9 8]});
G = graph([1 1 1 2 2 3 3 4 4 4 5 6], [2 3 4 4 5 4 6 5 6 7 7 7]);
[cycles, edgecycles] = cyclebasis(G);
asserts.isequal(cycles, {[1 2 4]; [1 3 4]; [2 4 5]; [3 4 6]; [4 5 7]; [4 6 7]});
asserts.isequal(edgecycles, {[1 4 3]; [2 6 3]; [4 8 5]; [6 9 7]; [8 11 10]; [9 12 10]});
asserts.isequal(numel(cyclebasis(graph([1 2], [2 3]))), 0);
%=============================================================================
% allpaths
G = graph(ones(4));
asserts.isequal(allpaths(G, 1, 3), {[1 2 3]; [1 2 4 3]; [1 3]; [1 4 2 3]; [1 4 3]});
asserts.isequal(allpaths(G, 2, 2), {2});
G = graph(ones(20), 'omitselfloops');
P = allpaths(G, 2, 5, 'MaxNumPaths', 10);
asserts.isequal(P{1}, [2 1 3 4 5]);
asserts.isequal(P{10}, [2 1 3 4 6 7 8 9 10 11 12 13 14 5]);
P = allpaths(G, 2, 5, 'MaxNumPaths', 10, 'MaxPathLength', 2);
asserts.isequal(P(1:5), {[2 1 5]; [2 3 5]; [2 4 5]; [2 5]; [2 6 5]});
asserts.isequal(P{10}, [2 11 5]);
P = allpaths(G, 2, 5, 'MaxNumPaths', 10, 'MinPathLength', 3);
asserts.isequal(P{1}, [2 1 3 4 5]);
s = [1 1 2 2 3 3 2 2 4 6 8 6 6 7 3 3 5 3];
t = [2 3 1 3 2 1 4 4 6 2 6 7 8 8 5 5 7 7];
names = {'A' 'B' 'C' 'D' 'E' 'F' 'G' 'H'};
G = digraph(s, t, [], names);
[paths, edgepaths] = allpaths(G, 'A', 'H');
asserts.isequal(paths{1}, {'A' 'B' 'C' 'E' 'G' 'H'});
asserts.isequal(edgepaths{1}, [1 4 9 13 17]);
%=============================================================================
% allcycles
G = digraph([1 2 3 6 5 5 4 6 9 8 8 7], [2 3 6 5 2 4 1 9 8 5 7 4]);
asserts.isequal(allcycles(G), {[1 2 3 6 5 4]; [1 2 3 6 9 8 5 4]; [1 2 3 6 9 8 7 4]; [2 3 6 5]; [2 3 6 9 8 5]});
G = digraph(s, t, [], names);
[cycles, edgecycles] = allcycles(G);
asserts.isequal(cycles{5}, {'A' 'C' 'E' 'G' 'H' 'F' 'B'});
asserts.isequal(edgecycles{5}, [2 9 13 17 18 14 3]);
G = graph(ones(20), 'omitselfloops');
C = allcycles(G, 'MaxNumCycles', 10);
asserts.isequal(C{1}, 1:3);
asserts.isequal(C{10}, 1:12);
C = allcycles(G, 'MaxNumCycles', 10, 'MaxCycleLength', 3);
asserts.isequal(C{1}, [1 2 3]);
asserts.isequal(C{10}, [1 2 12]);
C = allcycles(G, 'MaxNumCycles', 10, 'MinCycleLength', 4);
asserts.isequal(C{1}, 1:4);
asserts.isequal(C{10}, 1:13);
% 4-by-4 grid, nodes numbered by columns
[I, J] = ndgrid(1:4, 1:4);
id = I + 4 * (J - 1);
s = [reshape(id(1:3, :), 1, []), reshape(id(:, 1:3), 1, [])];
t = [reshape(id(2:4, :), 1, []), reshape(id(:, 2:4), 1, [])];
C = allcycles(graph(s, t));
asserts.isequal(numel(C), 213);
asserts.isequal(C(1:3), {[1 2 3 4 8 7 6 5]; [1 2 3 4 8 7 6 10 9 5]; [1 2 3 4 8 7 6 10 11 12 16 15 14 13 9 5]});
%=============================================================================
% random digraphs: same cycles as an exhaustive search, in lexicographic order
for trial = 1:25
  n = 6;
  A = rand(n) < 0.35;
  A(1:n + 1:end) = false;
  [s, t] = find(A);
  G = digraph(s, t);
  EN = G.Edges.EndNodes;
  expected = cell(0, 1);
  for first = 1:n
    stack = {first};
    while ~isempty(stack)
      path = stack{end};
      stack(end) = [];
      u = path(end);
      nexts = sort(EN(EN(:, 1) == u, 2), 'descend');
      for k = 1:numel(nexts)
        w = nexts(k);
        if w == first
          expected{end + 1, 1} = path;
        elseif w > first && ~any(path == w)
          stack{end + 1} = [path, w];
        end
      end
    end
  end
  keys = cellfun(@(c) sprintf('%02d', c), expected, 'UniformOutput', false);
  [~, order] = sort(keys);
  expected = reshape(expected(order), [], 1);
  C = allcycles(G);
  asserts.isequal(numel(C), numel(expected));
  for k = 1:numel(C)
    asserts.isequal(C{k}, expected{k});
  end
  lengths = cellfun(@numel, expected);
  asserts.isequal(allcycles(G, 'MaxCycleLength', 3), reshape(expected(lengths <= 3), [], 1));
  asserts.isequal(allcycles(G, 'MinCycleLength', 3, 'MaxCycleLength', 4), reshape(expected(lengths >= 3 & lengths <= 4), [], 1));
end
%=============================================================================
% self-loops and parallel edges
asserts.isequal(allcycles(graph([1 1 1], [1 2 2])), {1; [1 2]});
asserts.isequal(hascycles(graph([1 2], [2 3])), false);
%=============================================================================
% condensation
G = digraph([1 2 3 3 4 5 5 6], [2 3 1 4 5 6 4 5]);
C = condensation(G);
asserts.isequal(numnodes(C), 2);
bins = conncomp(G);
asserts.isequal(C.Edges.EndNodes, [bins(3) bins(4)]);
asserts.istrue(isdag(C));
%=============================================================================
