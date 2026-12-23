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
  isDiscrete = sys.TsValue ~= 0;
  terms = channelTerms(sys);
  for k = 1:numel(terms)
    numerator = conj(terms{k}{1});
    denominator = conj(terms{k}{2});
    if isDiscrete
      numerator = fliplr(numerator);
      denominator = fliplr(denominator);
    else
      signs = (-1) .^ (numel(denominator) - 1:-1:0);
      if denominator(find(denominator ~= 0, 1)) * signs(find(denominator ~= 0, 1)) < 0
        signs = -signs;
      end
      numerator = numerator .* signs;
      denominator = denominator .* signs;
    end
    terms{k} = {numerator, denominator};
  end
  res = tf.fromTerms(terms, sys.TsValue);
  res.VariableValue = sys.VariableValue;
  res.TimeUnitValue = sys.TimeUnitValue;
end
%=============================================================================
