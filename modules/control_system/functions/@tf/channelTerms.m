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
  % {numerator, denominator} of each channel
  terms = cellfun(@(num, den) {num, den}, sys.NumeratorValue, sys.DenominatorValue, 'UniformOutput', false);
end
%=============================================================================
