%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function name = ssp_local(node)
  % Local name of an XML node tag ("ssd:System" -> "System").
  name = node.tag;
  k = find(name == ':', 1);
  if ~isempty(k)
    name = name(k + 1:end);
  end
end
%=============================================================================
