%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function count = ndims(sys)
  count = 2;
  if lti.isModelArray(sys)
    count = 2 + ndims(sys.ModelsValue);
  end
end
%=============================================================================
