%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--ADV-CLI MODE-->
%=============================================================================
networkFigureVisible = 'off';
networkFrameCount = 3;
networkCommunityCount = 4;
networkCommunitySize = 15;
run([modulepath('graph_algorithms', 'root'), '/examples/network_communities.m']);
assert_istrue(numnodes(networkGraph) > networkCommunitySize);
assert_isequal(max(conncomp(networkGraph)), 1);
assert_isapprox(sum(networkRank), 1, 1e-10);
assert_isequal(numel(networkTopBridges), min(5, sum(networkBridge)));
assert_istrue(all(isfinite(get(networkPlot, 'XData'))));
close(networkFigure);
%=============================================================================
