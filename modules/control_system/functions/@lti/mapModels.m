%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function value = mapModels(fcn, varargin)
  % applies a function to each model of the arrays, the other arguments being shared
  values = lti.mapOutputs(1, fcn, varargin);
  value = values{1};
end
%=============================================================================
