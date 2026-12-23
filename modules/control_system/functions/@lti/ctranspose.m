%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function sys = ctranspose(sys)
  % adjoint model: s is replaced by -s, or z by 1/z
  if lti.isModelArray(sys)
    sys = lti.mapModels(@ctranspose, sys);
    return
  end
  if lti.hasChannelDelay(sys) || (isa(sys, 'ss') && ~isempty(sys.InternalDelayValue))
    error('Nelson:control_system:noncausalConjugate', 'The conjugate of a model with time delays is noncausal.');
  end
  sys = conjugateData(transpose(sys));
end
%=============================================================================
