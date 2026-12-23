%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function displayModelProperties(sys, plainFallback)
  if nargin < 2
    plainFallback = '';
  end
  __display_expandable_text__(_('Model Properties'), propertiesText(sys), plainFallback);
end
%=============================================================================
