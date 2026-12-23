%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function res = ltiHasDelay(sys)
  % true when the model has a delay of any kind
  res = lti.hasChannelDelay(sys) || (isa(sys, 'ss') && ~isempty(sys.InternalDelay));
end
%=============================================================================
