%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [H, w, Ts] = frdata(sys, option)
  % [response, frequency, Ts] = frdata(sys)
  % frdata(sys, 'v') returns a column for a model with one input and one output
  narginchk(1, 2);
  nargoutchk(0, 3);
  H = sys.ResponseData;
  if nargin > 1
    if ~strcmp(option, 'v')
      error('Nelson:control_system:invalidOption', '%s expected.', "'v'");
    end
    if isequal(size(sys), [1, 1])
      H = H(:);
    end
  end
  w = sys.Frequency;
  Ts = sys.Ts;
end
%=============================================================================
