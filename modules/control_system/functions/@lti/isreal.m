%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function res = isreal(sys)
  % true when all coefficients are real
  if lti.isModelArray(sys)
    res = lti.collectModels(sys, @isreal);
    res = all(res(:));
    return
  end
  if isa(sys, 'ss')
    values = {sys.A, sys.B, sys.C, sys.D, sys.E};
  else
    sys = tf(sys);
    values = [sys.Numerator(:); sys.Denominator(:)];
  end
  isRealValue = cellfun(@isreal, values);
  res = all(isRealValue(:));
end
%=============================================================================
