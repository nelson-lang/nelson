%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function sys = assignProperty(sys, name, value)
  switch name
    case 'Z'
      sys.Z = value;
    case 'P'
      sys.P = value;
      if isscalar(sys.PValue)
        sys.PValue = repmat(sys.PValue, size(sys.KValue));
      end
    case 'K'
      sys.K = value;
    otherwise
      sys.(name) = value;
      return
  end
  if ~isequal(size(sys.ZValue), size(sys.KValue)) || ~isequal(size(sys.PValue), size(sys.KValue))
    error('Nelson:control_system:zpkSizes', 'Zeros, poles and gains must have the same number of outputs and inputs.');
  end
end
%=============================================================================
