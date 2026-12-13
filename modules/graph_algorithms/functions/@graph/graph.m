%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
classdef graph
  % graph Graph with undirected edges.
  properties (Dependent)
    Edges
    Nodes
  end
  properties (Hidden)
    EndNodesData = zeros(0, 2)
    EdgeData = []
    NodeData = []
    NodeCount = 0
  end
  methods
    %-------------------------------------------------------------------------
    function G = graph(varargin)
      if nargin == 1 && isa(varargin{1}, 'graph')
        G = varargin{1};
        return
      end
      [S, T, EdgeData, NodeData, N] = nelson.graph_algorithms.internal.construct(false, varargin{:});
      G.EndNodesData = [S, T];
      G.EdgeData = EdgeData;
      G.NodeData = NodeData;
      G.NodeCount = N;
    end
    %-------------------------------------------------------------------------
    function value = get.Edges(G)
      value = nelson.graph_algorithms.internal.edgesTable(G.EndNodesData, G.EdgeData, G.NodeData);
    end
    %-------------------------------------------------------------------------
    function G = set.Edges(G, value)
      G.EdgeData = nelson.graph_algorithms.internal.setEdges(value, G.EndNodesData, G.NodeData);
    end
    %-------------------------------------------------------------------------
    function value = get.Nodes(G)
      value = G.NodeData;
    end
    %-------------------------------------------------------------------------
    function G = set.Nodes(G, value)
      G.NodeData = nelson.graph_algorithms.internal.setNodes(value, G.NodeCount);
    end
    %-------------------------------------------------------------------------
    function n = numnodes(G)
      n = G.NodeCount;
    end
    %-------------------------------------------------------------------------
    function n = numedges(G)
      n = size(G.EndNodesData, 1);
    end
    %-------------------------------------------------------------------------
    function disp(G)
      nelson.graph_algorithms.internal.displayGraph(G, 'graph');
    end
    %-------------------------------------------------------------------------
    function display(G, name)
      if nargin < 2
        name = inputname(1);
      end
      if ~isempty(name)
        fprintf('%s =\n\n', name);
      end
      nelson.graph_algorithms.internal.displayGraph(G, 'graph');
    end
    %-------------------------------------------------------------------------
    function ids = findnode(G, nodeIDs)
      ids = nelson.graph_algorithms.internal.findNode(G.NodeData, G.NodeCount, nodeIDs);
    end
    %-------------------------------------------------------------------------
    function varargout = findedge(G, varargin)
      [varargout{1:max(nargout, 1)}] = nelson.graph_algorithms.internal.findEdge(G.EndNodesData, G.NodeData, ...
        G.NodeCount, false, nargout, false, varargin{:});
    end
    %-------------------------------------------------------------------------
    function c = edgecount(G, s, t)
      [idx, pairs] = nelson.graph_algorithms.internal.findEdge(G.EndNodesData, G.NodeData, G.NodeCount, false, 2, ...
        true, s, t);
      sId = findnode(G, s);
      tId = findnode(G, t);
      nbPairs = max(numel(sId), numel(tId));
      c = accumarray(pairs(:), 1, [nbPairs, 1]);
      if isempty(idx)
        c = zeros(nbPairs, 1);
      end
    end
    %-------------------------------------------------------------------------
    function tf = ismultigraph(G)
      tf = nelson.graph_algorithms.internal.query('ismultigraph', G.NodeCount, G.EndNodesData, [], false);
    end
    %-------------------------------------------------------------------------
    function G = addedge(G, varargin)
      [G.EndNodesData, G.EdgeData, G.NodeData, G.NodeCount] = nelson.graph_algorithms.internal.addEdge(G.EndNodesData, G.EdgeData, G.NodeData, G.NodeCount, false, varargin{:});
    end
    %-------------------------------------------------------------------------
    function G = rmedge(G, varargin)
      [G.EndNodesData, G.EdgeData] = nelson.graph_algorithms.internal.rmEdge(G.EndNodesData, G.EdgeData, G.NodeData, G.NodeCount, false, varargin{:});
    end
    %-------------------------------------------------------------------------
    function G = addnode(G, value)
      [G.NodeData, G.NodeCount] = nelson.graph_algorithms.internal.addNode(G.NodeData, G.NodeCount, value);
    end
    %-------------------------------------------------------------------------
    function G = rmnode(G, nodeIDs)
      [G.EndNodesData, G.EdgeData, G.NodeData, G.NodeCount] = nelson.graph_algorithms.internal.rmNode(G.EndNodesData, G.EdgeData, G.NodeData, G.NodeCount, nodeIDs);
    end
    %-------------------------------------------------------------------------
    function [H, idx] = reordernodes(G, order)
      [H, idx] = nelson.graph_algorithms.internal.reorderNodes(G, order, false);
    end
    %-------------------------------------------------------------------------
    function H = subgraph(G, nodeIDs)
      H = nelson.graph_algorithms.internal.subgraph(G, nodeIDs, false);
    end
    %-------------------------------------------------------------------------
    function varargout = simplify(G, varargin)
      [varargout{1:max(nargout, 1)}] = nelson.graph_algorithms.internal.simplify(G, false, varargin{:});
    end
    %-------------------------------------------------------------------------
    function A = adjacency(G, varargin)
      A = nelson.graph_algorithms.internal.adjacency(G.EndNodesData, G.EdgeData, G.NodeCount, false, varargin{:});
    end
    %-------------------------------------------------------------------------
    function I = incidence(G)
      I = nelson.graph_algorithms.internal.incidence(G.EndNodesData, G.NodeCount);
    end
    %-------------------------------------------------------------------------
    function nodeIDs = neighbors(G, nodeID)
      nodeIDs = nelson.graph_algorithms.internal.neighbors(G, nodeID, 'neighbors', false);
    end
    %-------------------------------------------------------------------------
    function [eid, nid] = outedges(G, nodeID)
      [eid, nid] = nelson.graph_algorithms.internal.incidentEdges(G, nodeID, 'out', false);
    end
    %-------------------------------------------------------------------------
    function d = degree(G, nodeIDs)
      [d, ~] = nelson.graph_algorithms.internal.query('degree', G.NodeCount, G.EndNodesData, [], false);
      if nargin > 1
        d = nelson.graph_algorithms.internal.degreeOf(d, G.NodeData, G.NodeCount, nodeIDs);
      end
    end
    %-------------------------------------------------------------------------
    function L = laplacian(G)
      L = nelson.graph_algorithms.internal.laplacian(G.EndNodesData, G.NodeCount);
    end
    %-------------------------------------------------------------------------
    function varargout = bfsearch(G, s, varargin)
      [T, E] = nelson.graph_algorithms.internal.graphSearch(G, false, false, s, nargout > 1, varargin{:});
      varargout{1} = T;
      if nargout > 1
        varargout{2} = E;
      end
    end
    %-------------------------------------------------------------------------
    function varargout = dfsearch(G, s, varargin)
      [T, E] = nelson.graph_algorithms.internal.graphSearch(G, false, true, s, nargout > 1, varargin{:});
      varargout{1} = T;
      if nargout > 1
        varargout{2} = E;
      end
    end
    %-------------------------------------------------------------------------
    function [P, d, edgepath] = shortestpath(G, s, t, varargin)
      [P, d, edgepath] = nelson.graph_algorithms.internal.shortestPath(G, false, s, t, varargin{:});
    end
    %-------------------------------------------------------------------------
    function [TR, D, E] = shortestpathtree(G, s, varargin)
      [TR, D, E] = nelson.graph_algorithms.internal.shortestPathTreeOf(G, false, s, varargin{:});
    end
    %-------------------------------------------------------------------------
    function d = distances(G, varargin)
      d = nelson.graph_algorithms.internal.distancesMatrix(G, false, varargin{:});
    end
    %-------------------------------------------------------------------------
    function [nodeIDs, dist] = nearest(G, s, d, varargin)
      [nodeIDs, dist] = nelson.graph_algorithms.internal.nearestNodes(G, false, s, d, varargin{:});
    end
    %-------------------------------------------------------------------------
    function [bins, binsizes] = conncomp(G, varargin)
      [bins, binsizes] = nelson.graph_algorithms.internal.connectedComponents(G, false, varargin{:});
    end
    %-------------------------------------------------------------------------
    function tf = hascycles(G)
      EN = G.EndNodesData;
      tf = nelson.graph_algorithms.internal.components('hascycles', G.NodeCount, EN(:, 1), EN(:, 2), false);
    end
    %-------------------------------------------------------------------------
    function [T, pred] = minspantree(G, varargin)
      [T, pred] = nelson.graph_algorithms.internal.minimumSpanningTree(G, varargin{:});
    end
    %-------------------------------------------------------------------------
    function [mf, GF, cs, ct] = maxflow(G, s, t, varargin)
      [mf, GF, cs, ct] = nelson.graph_algorithms.internal.maxFlow(G, false, s, t, varargin{:});
    end
    %-------------------------------------------------------------------------
    function C = centrality(G, type, varargin)
      C = nelson.graph_algorithms.internal.centralityOf(G, false, type, varargin{:});
    end
    %-------------------------------------------------------------------------
    function [P, edgeperm] = isomorphism(G1, G2, varargin)
      [P, edgeperm] = nelson.graph_algorithms.internal.isomorphismOf(G1, G2, false, varargin{:});
    end
    %-------------------------------------------------------------------------
    function tf = isisomorphic(G1, G2, varargin)
      if ~strcmp(class(G1), class(G2))
        error('Nelson:graph_algorithms:graphTypeMismatch', _('Both graphs must be of the same type.'));
      end
      if numnodes(G1) ~= numnodes(G2) || numedges(G1) ~= numedges(G2)
        tf = false;
        return
      end
      P = nelson.graph_algorithms.internal.isomorphismOf(G1, G2, false, varargin{:});
      tf = ~isempty(P) || numnodes(G1) == 0;
    end
    %-------------------------------------------------------------------------
    function [paths, edgepaths] = allpaths(G, s, t, varargin)
      [paths, edgepaths] = nelson.graph_algorithms.internal.allPathsOf(G, false, s, t, varargin{:});
    end
    %-------------------------------------------------------------------------
    function [cycles, edgecycles] = allcycles(G, varargin)
      [cycles, edgecycles] = nelson.graph_algorithms.internal.allCyclesOf(G, false, varargin{:});
    end
    %-------------------------------------------------------------------------
    function [cycles, edgecycles] = cyclebasis(G)
      EN = G.EndNodesData;
      [cycles, edgecycles] = nelson.graph_algorithms.internal.structure('cyclebasis', G.NodeCount, EN(:, 1), EN(:, 2), false);
      cycles = nelson.graph_algorithms.internal.namedRows(G, cycles, false);
    end
    %-------------------------------------------------------------------------
    function [bins, iC] = biconncomp(G, varargin)
      [bins, iC] = nelson.graph_algorithms.internal.biconnectedOf(G, varargin{:});
    end
    %-------------------------------------------------------------------------
    function [tree, ind] = bctree(G)
      [tree, ind] = nelson.graph_algorithms.internal.bcTreeOf(G);
    end
    %-------------------------------------------------------------------------
    function varargout = plot(G, varargin)
      h = nelson.graph_algorithms.internal.plotGraph(G, false, varargin{:});
      if nargout > 0
        varargout{1} = h;
      end
    end
    %-------------------------------------------------------------------------
    function [nodeCoords, edgeCoords] = layoutcoords(G, varargin)
      method = 'auto';
      opts = varargin;
      if ~isempty(opts)
        method = opts{1};
        opts = opts(2:end);
      end
      [weights, nodeNames] = nelson.graph_algorithms.internal.plotData(G);
      [x, y, z, edgeCoords] = nelson.graph_algorithms.internal.layoutCoords(G.NodeCount, G.EndNodesData, false, weights, nodeNames, method, opts{:});
      nodeCoords = [x, y, z];
    end
  end
end
%=============================================================================
