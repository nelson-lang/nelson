%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function sys = assignProperty(sys, name, value)
  switch name
    case 'Numerator'
      sys = assignCoefficients(sys, asCell(value), sys.DenominatorValue);
    case 'Denominator'
      sys = assignCoefficients(sys, sys.NumeratorValue, expandScalar(asCell(value), size(sys.NumeratorValue)));
    otherwise
      sys.(name) = value;
  end
end
%=============================================================================
function sys = assignCoefficients(sys, numerator, denominator)
  if ~isempty(numerator) && ~isempty(denominator)
    denominator = expandScalar(denominator, size(numerator));
    if ~isequal(size(numerator), size(denominator))
      error('Nelson:control_system:dimagree:numeratorDenominatorCompatibleSizes', ...
        'Numerator and Denominator must have compatible sizes.');
    end
    if any(cellfun(@(den) all(den == 0), denominator(:)))
      error('Nelson:control_system:invalidType', '%s expected.', 'Nonzero denominators');
    end
    [numerator, denominator] = lti.alignCoefficients(numerator, denominator, sys.VariableValue);
  end
  sys.NumeratorValue = numerator;
  sys.DenominatorValue = denominator;
end
%=============================================================================
function value = asCell(value)
  if ~iscell(value)
    value = {value};
  end
  if ~all(cellfun(@(x) isnumeric(x) && isvector(x), value(:)))
    error('Nelson:control_system:invalidType', '%s expected.', 'Non-empty coefficients');
  end
end
%=============================================================================
function value = expandScalar(value, count)
  if isscalar(value)
    value = repmat(value, count);
  end
end
%=============================================================================
