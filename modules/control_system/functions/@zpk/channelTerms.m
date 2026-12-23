%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function terms = channelTerms(sys)
  % {zeros, poles, gain} of each channel
  terms = cellfun(@(z, p, k) {z, p, k}, sys.ZValue, sys.PValue, num2cell(sys.KValue), 'UniformOutput', false);
end
%=============================================================================
