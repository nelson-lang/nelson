%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function display(varargin)
  sys = varargin{1};
  if nargin >= 2
    name = varargin{2};
  else
    name = inputname(1);
  end
  if lti.isModelArray(sys)
    displayArray(sys, name);
    return
  end
  lti.displayHeader(name);
  if isempty(sys)
    disp(['  ', _('Empty transfer function.')]);
    lti.displaySeparator();
    return
  end
  numerators = sys.Numerator;
  denominators = sys.Denominator;
  for k = 1:numel(numerators)
    [numerators{k}, denominators{k}] = channelText(numerators{k}, denominators{k}, sys.Variable);
  end
  displayChannels(sys, numerators, denominators);
  if nargin > 2
    return
  end
  displayFooter(sys, _('Continuous-time transfer function.'), _('Discrete-time transfer function.'));
end
%=============================================================================
function [numerator, denominator] = channelText(numerator, denominator, variable)
  % the leading coefficient of the denominator is positive, and a constant goes to the numerator
  leading = denominator(find(denominator, 1));
  if isscalar(denominator)
    numerator = numerator / denominator;
    denominator = 1;
  elseif isreal(leading) && leading < 0
    numerator = -numerator;
    denominator = -denominator;
  end
  numerator = polynomialText(numerator, variable);
  denominator = polynomialText(denominator, variable);
end
%=============================================================================
function txt = polynomialText(coefficients, variable)
  if endsWith(variable, '^-1')
    powers = 0:-1:1 - numel(coefficients);
    variable = variable(1);
  else
    powers = numel(coefficients) - 1:-1:0;
  end
  txt = '';
  for k = find(coefficients)
    coefficient = coefficients(k);
    isNegative = isreal(coefficient) && coefficient < 0;
    if isNegative
      coefficient = -coefficient;
    end
    term = coefficientText(coefficient);
    if powers(k) ~= 0
      power = variable;
      if powers(k) ~= 1
        power = [variable, '^', int2str(powers(k))];
      end
      if strcmp(term, '1')
        term = power;
      else
        term = [term, ' ', power];
      end
    end
    if isempty(txt)
      if isNegative
        txt = '-';
      end
      txt = [txt, term];
    elseif isNegative
      txt = [txt, ' - ', term];
    else
      txt = [txt, ' + ', term];
    end
  end
  if isempty(txt)
    txt = '0';
  end
end
%=============================================================================
function txt = coefficientText(value)
  if isreal(value) && value == fix(value) && value < 1e6
    txt = int2str(value);
  else
    txt = lti.numberText(value, 4);
  end
end
%=============================================================================
