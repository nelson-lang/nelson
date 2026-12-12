%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
G = graph([1 2 3], [2 3 1], [10 20 30]);
asserts.isequal(G.Edges.Weight, [10; 30; 20]);
G.Edges.Weight(3) = 2;
asserts.isequal(G.Edges.Weight, [10; 30; 2]);
%=============================================================================
% value semantics
H = G;
H.Edges.Weight(1) = 99;
asserts.isequal(G.Edges.Weight(1), 10);
asserts.isequal(H.Edges.Weight(1), 99);
%=============================================================================
% new edge and node variables
G.Edges.Color = {'r'; 'g'; 'b'};
asserts.isequal(G.Edges.Color{2}, 'g');
G.Nodes.Name = {'a'; 'b'; 'c'};
asserts.isequal(G.Edges.EndNodes, {'a', 'b'; 'a', 'c'; 'b', 'c'});
G.Nodes.Size = [1; 2; 3];
asserts.isequal(G.Nodes.Size, [1; 2; 3]);
%=============================================================================
% the number of edges and the end nodes are read-only through the tables
asserts.checkerror('G.Edges.EndNodes(1, 1) = {''c''};', _('EndNodes cannot be modified. Use addedge, rmedge or flipedge.'));
asserts.checkerror('G.Edges = G.Edges(1:2, :);', _('The number of edges cannot be changed by modifying the Edges table. Use addedge or rmedge.'));
asserts.checkerror('G.Nodes = G.Nodes(1:2, :);', _('The number of nodes cannot be changed by modifying the Nodes table. Use addnode or rmnode.'));
asserts.checkerror('G.Nodes.Name = {''a''; ''a''; ''c''};', _('Node names must be nonempty and unique.'));
%=============================================================================
% display
txt = evalc('disp(G)');
asserts.istrue(contains(txt, 'graph with properties:'));
asserts.istrue(contains(txt, ['Edges: [3' char(215) '3 table]']));
asserts.istrue(contains(txt, ['Nodes: [3' char(215) '2 table]']));
D = digraph([1 2], [2 3]);
txt = evalc('disp(D)');
asserts.istrue(contains(txt, 'digraph with properties:'));
asserts.istrue(contains(txt, ['Edges: [2' char(215) '1 table]']));
%=============================================================================
