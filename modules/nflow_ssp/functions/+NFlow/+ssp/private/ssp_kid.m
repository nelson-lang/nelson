%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function kid = ssp_kid(node, localName, nsKind)
  % First child element of node with the given local name, or [] if none.
  if nargin < 3
    nsKind = '';
  end
  kids = ssp_kids(node, localName, nsKind);
  if isempty(kids)
    kid = [];
  else
    kid = kids{1};
  end
end
%=============================================================================
