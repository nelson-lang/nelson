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
    sys = zpk();
    sys.ZValue = cell(size(terms));
    sys.PValue = cell(size(terms));
    sys.KValue = zeros(size(terms));
    sys.TsValue = Ts;
    return
  end
  z = cellfun(@(term) term{1}, terms, 'UniformOutput', false);
  p = cellfun(@(term) term{2}, terms, 'UniformOutput', false);
  k = cellfun(@(term) term{3}, terms);
  sys = zpk(z, p, k, Ts);
end
%=============================================================================
