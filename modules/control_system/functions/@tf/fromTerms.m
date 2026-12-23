%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function sys = fromTerms(terms, Ts)
  if isempty(terms)
    sys = tf();
    sys.NumeratorValue = cell(size(terms));
    sys.DenominatorValue = cell(size(terms));
    sys.TsValue = Ts;
    return
  end
  numerators = cellfun(@(term) term{1}, terms, 'UniformOutput', false);
  denominators = cellfun(@(term) term{2}, terms, 'UniformOutput', false);
  sys = tf(numerators, denominators, Ts);
end
%=============================================================================
