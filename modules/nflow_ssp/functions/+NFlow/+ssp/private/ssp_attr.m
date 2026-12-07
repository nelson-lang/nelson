%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function value = ssp_attr(node, name, defaultValue)
  % Attribute value of an XML node, or defaultValue ('' by default).
  if nargin < 3
    defaultValue = '';
  end
  value = defaultValue;
  if isempty(node) || isempty(node.attributes)
    return
  end
  idx = find(strcmp(node.attributes(:, 1), name), 1);
  if ~isempty(idx)
    value = node.attributes{idx, 2};
  end
end
%=============================================================================
