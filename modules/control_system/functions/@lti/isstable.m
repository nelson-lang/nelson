%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function res = isstable(sys, option)
  % true when all the poles are in the stable region
  narginchk(1, 2);
  nargoutchk(0, 1);
  if nargin == 2 && ~strncmp(option, 'elem', 4)
    error('Nelson:control_system:invalidOption', '%s expected.', "'elem'");
  end
  if lti.isModelArray(sys)
    res = lti.collectModels(sys, @isstable);
    if nargin < 2
      res = all(res(:));
    end
    return
  end
  if isa(sys, 'ss') && ~isempty(sys.InternalDelay)
    error('Nelson:control_system:internalDelayNotSupported', ...
      'This operation is not supported for models with internal delays.');
  end
  poles = pole(sys);
  if isct(sys)
    res = all(real(poles) < 0);
  else
    res = all(abs(poles) < 1);
  end
end
%=============================================================================
