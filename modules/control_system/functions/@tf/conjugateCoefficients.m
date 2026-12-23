%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function sys = conjugateCoefficients(sys)
  sys.NumeratorValue = cellfun(@conj, sys.NumeratorValue, 'UniformOutput', false);
  sys.DenominatorValue = cellfun(@conj, sys.DenominatorValue, 'UniformOutput', false);
end
%=============================================================================
