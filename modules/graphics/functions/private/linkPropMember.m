%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function tf = linkPropMember(objects, list)
  % whether each graphics object is in the list
  tf = false(size(objects));
  for k = 1:numel(objects)
    tf(k) = any(objects(k) == list);
  end
end
%=============================================================================
