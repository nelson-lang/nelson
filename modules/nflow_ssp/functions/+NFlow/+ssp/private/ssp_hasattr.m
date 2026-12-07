%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function tf = ssp_hasattr(node, name)
  % True when the XML node carries the attribute.
  tf = ~isempty(node) && ~isempty(node.attributes) && any(strcmp(node.attributes(:, 1), name));
end
%=============================================================================
