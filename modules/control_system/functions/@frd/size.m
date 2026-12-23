%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function varargout = size(sys, position)
  narginchk(1, 2);
  if lti.isModelArray(sys)
    if nargin == 1
      varargout = lti.arraySize(sys, nargout);
    else
      varargout = lti.arraySize(sys, nargout, position);
    end
    return
  end
  nargoutchk(0, 2);
  ny = size(sys.ResponseValue, 1);
  nu = size(sys.ResponseValue, 2);
  if nargin == 2
    if position < 1
      error('Nelson:validators:mustBePositiveInteger', '%s must be a positive integer.', 'Second argument');
    end
    sz = [ny, nu, 1];
    varargout{1} = sz(min(position, 3));
  elseif nargout == 0
    disp(sprintf(_('Frequency response data with %d outputs, %d inputs, and %d frequencies.'), ny, nu, ...
      numel(sys.FrequencyValue)));
  elseif nargout == 1
    varargout{1} = [ny, nu];
  else
    varargout = {ny, nu};
  end
end
%=============================================================================
