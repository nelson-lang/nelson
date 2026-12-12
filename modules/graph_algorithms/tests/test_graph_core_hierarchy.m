%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% internal core: forest given by a parent array (0 for roots)
parent = [0 1 1 2 2 0 6];
asserts.isequal(nelson.graph_algorithms.internal.hierarchy('depth', parent), [0; 1; 1; 2; 2; 0; 1]);
asserts.isequal(nelson.graph_algorithms.internal.hierarchy('ancestors', parent, 5), [5; 2; 1]);
asserts.isequal(nelson.graph_algorithms.internal.hierarchy('lca', parent, 4, 5), 2);
asserts.isequal(nelson.graph_algorithms.internal.hierarchy('lca', parent, 4, 3), 1);
asserts.isequal(nelson.graph_algorithms.internal.hierarchy('lca', parent, 4, 7), 0);
asserts.isequal(nelson.graph_algorithms.internal.hierarchy('lca', parent, 4, 4), 4);
asserts.istrue(nelson.graph_algorithms.internal.hierarchy('isancestor', parent, 1, 5));
asserts.isfalse(nelson.graph_algorithms.internal.hierarchy('isancestor', parent, 3, 5));
asserts.checkerror('nelson.graph_algorithms.internal.hierarchy(''depth'', [2 1])', _('parent must not contain a cycle.'));
%=============================================================================
% internal core queries
asserts.isequal(nelson.graph_algorithms.internal.query('successors', 3, [1 1 2], [2 3 3], true, 1), [2; 3]);
asserts.isequal(nelson.graph_algorithms.internal.query('predecessors', 3, [1 1 2], [2 3 3], true, 3), [1; 2]);
asserts.isequal(nelson.graph_algorithms.internal.query('neighbors', 3, [1 2], [2 3], true, 2), [1; 3]);
asserts.istrue(nelson.graph_algorithms.internal.query('ismultigraph', 2, [1 1], [2 2], false));
asserts.isfalse(nelson.graph_algorithms.internal.query('ismultigraph', 2, [1 2], [2 1], true));
asserts.istrue(nelson.graph_algorithms.internal.query('ismultigraph', 2, [1 2], [2 1], false));
%=============================================================================
