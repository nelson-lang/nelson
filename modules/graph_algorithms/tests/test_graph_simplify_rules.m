%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
G = graph([1 1 1 2 2], [2 2 3 3 3], [1 2 3 4 5]);
G.Edges.Code = [5; 4; 3; 2; 1];
%=============================================================================
% first, last, min and max keep a whole row of the edge table
H = simplify(G, 'first');
asserts.isequal(H.Edges.Weight, [1; 3; 4]);
asserts.isequal(H.Edges.Code, [5; 3; 2]);
H = simplify(G, 'last');
asserts.isequal(H.Edges.Weight, [2; 3; 5]);
asserts.isequal(H.Edges.Code, [4; 3; 1]);
H = simplify(G, 'min', 'PickVariable', 'Weight');
asserts.isequal(H.Edges.Weight, [1; 3; 4]);
asserts.isequal(H.Edges.Code, [5; 3; 2]);
H = simplify(G, 'min', 'PickVariable', 3);
asserts.isequal(H.Edges.Weight, [2; 3; 5]);
asserts.isequal(H.Edges.Code, [4; 3; 1]);
%=============================================================================
% sum and mean keep only the aggregated variables
H = simplify(G, 'mean');
asserts.isequal(H.Edges.Properties.VariableNames, {'EndNodes', 'Weight'});
asserts.isequal(H.Edges.Weight, [1.5; 3; 4.5]);
H = simplify(G, 'sum', 'AggregationVariables', {'Weight', 'Code'});
asserts.isequal(H.Edges.Weight, [3; 3; 9]);
asserts.isequal(H.Edges.Code, [9; 3; 3]);
[H, ei, ec] = simplify(G, 'sum', 'AggregationVariables', 'Code');
asserts.isequal(H.Edges.Properties.VariableNames, {'EndNodes', 'Code'});
asserts.isequal(H.Edges.Code, [9; 3; 3]);
asserts.isequal(ei, [1; 1; 2; 3; 3]);
asserts.isequal(ec, [2; 1; 2]);
H = simplify(G, 'sum', 'AggregationVariables', 2);
asserts.isequal(H.Edges.Properties.VariableNames, {'EndNodes', 'Weight'});
asserts.isequal(H.Edges.Weight, [3; 3; 9]);
%=============================================================================
% a graph without weights
H = simplify(graph([1 1 2], [2 2 3]), 'sum', 'AggregationVariables', {});
asserts.isequal(H.Edges.Properties.VariableNames, {'EndNodes'});
asserts.isequal(H.Edges.EndNodes, [1 2; 2 3]);
asserts.checkerror('simplify(graph([1 1 2], [2 2 3]), ''min'')', ...
  _('The graph has no Weight variable: give the PickVariable option.'));
G = graph([1 1 2], [2 2 3]);
G.Edges.Code = [7; 8; 9];
asserts.checkerror('simplify(G, ''sum'')', ...
  _('The graph has no Weight variable: give the AggregationVariables option.'));
H = simplify(G, 'mean', 'AggregationVariables', 'Code');
asserts.isequal(H.Edges.Code, [7.5; 9]);
%=============================================================================
