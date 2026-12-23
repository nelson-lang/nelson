%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function sys = mldivide(left, right)
  if lti.isModelArray(left, right)
    sys = lti.mapModels(@mldivide, left, right);
    return
  end
  [left, right] = lti.toCommonModel(left, right);
  sys = lti.undefinedQuotient(inv(left) * right);
end
%=============================================================================
