%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function displayGraph(G, className)
  % Internal: display of graph and digraph objects.
  E = G.Edges;
  fprintf('  %s with properties:\n\n', className);
  fprintf('    Edges: [%d%s%d table]\n', height(E), char(215), width(E));
  fprintf('    Nodes: [%d%s%d table]\n\n', numnodes(G), char(215), width(G.Nodes));
end
%=============================================================================
