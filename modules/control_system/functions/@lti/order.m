%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function count = order(sys)
  % number of states of the model, without the delays
  if lti.isModelArray(sys)
    count = lti.collectModels(sys, @order);
    return
  end
  if isa(sys, 'ss')
    count = size(sys.A, 1);
  else
    count = size(lti.realizeChannels(sys), 1);
  end
end
%=============================================================================
