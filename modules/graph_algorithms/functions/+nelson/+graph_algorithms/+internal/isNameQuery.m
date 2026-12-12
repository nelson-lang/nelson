%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function tf = isNameQuery(nodeIDs)
  % Internal: true when nodeIDs are given as names.
  tf = ischar(nodeIDs) || iscellstr(nodeIDs) || isstring(nodeIDs) || iscategorical(nodeIDs);
end
%=============================================================================
