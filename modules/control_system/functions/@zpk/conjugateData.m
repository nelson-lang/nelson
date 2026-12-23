%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function res = conjugateData(sys)
  terms = channelTerms(sys);
  for k = 1:numel(terms)
    z = conj(terms{k}{1});
    p = conj(terms{k}{2});
    gain = conj(terms{k}{3});
    if sys.TsValue == 0
      gain = gain * (-1) ^ (numel(z) - numel(p));
      terms{k} = {-z, -p, gain};
    else
      excess = numel(p) - numel(z);
      z0 = z(z ~= 0);
      p0 = p(p ~= 0);
      gain = gain * real(prod(-z0) / prod(-p0));
      terms{k} = {[1 ./ z0; zeros(max(excess, 0), 1)], [1 ./ p0; zeros(max(-excess, 0), 1)], gain};
    end
  end
  res = zpk.fromTerms(terms, sys.TsValue);
  res.VariableValue = sys.VariableValue;
  res.TimeUnitValue = sys.TimeUnitValue;
end
%=============================================================================
