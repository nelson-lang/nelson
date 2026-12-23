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
    disp(['  ', _('Empty zero-pole-gain model.')]);
    lti.displaySeparator();
    return
  end
  numerators = cell(size(sys.Z));
  denominators = cell(size(sys.Z));
  for k = 1:numel(numerators)
    [numerators{k}, denominators{k}] = channelText(sys, sys.Z{k}, sys.P{k}, sys.K(k));
  end
  displayChannels(sys, numerators, denominators);
  if ~strcmp(sys.DisplayFormat, 'roots') && sys.Ts ~= 0 && ~isstatic(sys)
    disp(sprintf(_('with %s'), ['w = (', sys.Variable(1), '-1)/Ts']));
    lti.displaySeparator();
  end
  if nargin > 2
    return
  end
  displayFooter(sys, _('Continuous-time zero/pole/gain model.'), _('Discrete-time zero/pole/gain model.'));
end
%=============================================================================
function [numerator, denominator] = channelText(sys, zeros, poles, gain)
  if strcmp(sys.DisplayFormat, 'roots')
    numerator = rootFactors(zeros, sys.Variable);
    denominator = rootFactors(poles, sys.Variable);
    if endsWith(sys.Variable, '^-1')
      degree = numel(poles) - numel(zeros);
      delay = [sys.Variable(1), '^-', int2str(abs(degree))];
      if degree > 0
        numerator = [delay, ' ', numerator];
      elseif degree < 0
        denominator = [delay, ' ', denominator];
      end
    end
  else
    [numerator, numeratorGain] = normalizedFactorString(zeros, sys);
    [denominator, denominatorGain] = normalizedFactorString(poles, sys);
    gain = gain * numeratorGain / denominatorGain;
  end
  if gain == 0
    numerator = '0';
  elseif isempty(numerator)
    numerator = lti.numberText(gain, 5);
  elseif gain == -1
    numerator = ['- ', numerator];
  elseif gain ~= 1
    numerator = [lti.numberText(gain, 5), ' ', numerator];
  end
  if isempty(denominator)
    denominator = '1';
  end
end
%=============================================================================
function [str, gain] = normalizedFactorString(roots, sys)
  % factors equal to one at low frequency, and the gain taken out of them
  roots = roots(:);
  variableName = sys.Variable;
  gain = 1;
  if isdt(sys)
    Ts = abs(sys.Ts);
    roots = (roots - 1) / Ts;
    variableName = 'w';
    gain = Ts^numel(roots);
  end
  isTimeConstant = strcmp(sys.DisplayFormat, 'time constant');
  tol = 1e-10 * max([1; abs(roots)]);
  used = false(numel(roots), 1);
  factors = {};
  for i = 1:numel(roots)
    if used(i)
      continue
    end
    used(i) = true;
    r = roots(i);
    if abs(r) <= tol
      factors{end + 1} = variableName;
      continue
    end
    if abs(imag(r)) <= tol
      gain = gain * -real(r);
      ratio = scaledVariable(variableName, abs(real(r)), isTimeConstant, false);
      factors{end + 1} = ['(1', signChar(-real(r)), ratio, ')'];
      continue
    end
    partner = findConjugate(roots, used, r, tol);
    if partner == 0
      gain = gain * -r;
      factors{end + 1} = ['(1 - ', variableName, '/(', lti.numberText(r, 4), '))'];
      continue
    end
    used(partner) = true;
    gain = gain * abs(r)^2;
    ratio = scaledVariable(variableName, abs(r), isTimeConstant, true);
    damping = -2 * real(r) / abs(r);
    middle = '';
    if abs(damping) > eps
      middle = [' ', signChar(damping), ' ', lti.numberText(abs(damping), 4), ratio];
    end
    factors{end + 1} = ['(1', middle, ' + ', ratio, '^2)'];
  end
  str = groupAndJoinFactors(factors);
end
%=============================================================================
function txt = scaledVariable(name, frequency, isTimeConstant, isParenthesized)
  if frequency == 1
    txt = name;
  elseif isTimeConstant
    txt = [lti.numberText(1 / frequency, 4), name];
  else
    txt = [name, '/', lti.numberText(frequency, 4)];
  end
  if isParenthesized
    txt = ['(', txt, ')'];
  end
end
%=============================================================================
function txt = rootFactors(roots, variable)
  roots = roots(:);
  isInverse = endsWith(variable, '^-1');
  tol = 1e-10 * max([1; abs(roots)]);
  isZero = abs(roots) <= tol;
  isReal = ~isZero & abs(imag(roots)) <= tol;
  factors = {};
  if ~isInverse
    factors = repmat({variable}, 1, nnz(isZero));
  end
  for value = nearestOrder(real(roots(isReal)))
    factors{end + 1} = linearFactor(value, variable, isInverse);
  end
  roots = complexOrder(roots(~isZero & ~isReal));
  used = false(numel(roots), 1);
  for i = 1:numel(roots)
    if used(i)
      continue
    end
    used(i) = true;
    partner = findConjugate(roots, used, roots(i), tol);
    if partner > 0
      used(partner) = true;
      factors{end + 1} = quadraticFactor(roots(i), variable, isInverse);
    else
      factors{end + 1} = linearFactor(roots(i), variable, isInverse);
    end
  end
  txt = groupAndJoinFactors(factors);
end
%=============================================================================
function values = nearestOrder(values)
  % each value follows when it is the closest to one of those already placed
  rest = reshape(values, 1, []);
  values = rest(1:min(1, numel(rest)));
  distance = Inf(1, numel(rest) - 1);
  rest = rest(2:end);
  while ~isempty(rest)
    last = values(end);
    distance = min(distance, abs(rest - last) ./ min(abs(rest), abs(last)));
    [~, k] = min(distance);
    values(end + 1) = rest(k);
    rest(k) = [];
    distance(k) = [];
  end
end
%=============================================================================
function roots = complexOrder(roots)
  % by imaginary part, with each conjugate after its root
  tol = 1e-10 * max([1; abs(roots)]);
  above = roots(imag(roots) > 0);
  below = roots(imag(roots) < 0);
  roots = zeros(0, 1);
  [~, order] = sort(imag(above));
  above = above(order);
  while ~isempty(above)
    isSame = abs(imag(above) - imag(above(1))) <= tol;
    for value = nearestOrder(real(above(isSame)))
      roots = [roots; value + 1i * imag(above(1))];
    end
    above = above(~isSame);
  end
  pairs = zeros(0, 1);
  for k = 1:numel(roots)
    pairs = [pairs; roots(k)];
    j = find(abs(below - conj(roots(k))) <= tol, 1);
    if ~isempty(j)
      pairs = [pairs; below(j)];
      below(j) = [];
    end
  end
  roots = [pairs; below];
end
%=============================================================================
function txt = linearFactor(root, variable, isInverse)
  sign = '-';
  if imag(root) == 0 || real(root) == 0
    if real(root) < 0 || imag(root) < 0
      sign = '+';
      root = -root;
    end
  end
  value = lti.numberText(root, 4);
  if imag(root) ~= 0 && real(root) == 0
    value = [lti.numberText(imag(root), 4), 'i'];
    if imag(root) == 1
      value = 'i';
    end
  end
  if isInverse
    if strcmp(value, '1')
      value = '';
    end
    txt = ['(1', sign, value, variable, ')'];
  else
    txt = ['(', variable, sign, value, ')'];
  end
end
%=============================================================================
function txt = quadraticFactor(root, variable, isInverse)
  middle = -2 * real(root);
  last = lti.numberText(abs(root) ^ 2, 4);
  middleText = '';
  if middle ~= 0
    value = lti.numberText(abs(middle), 4);
    if strcmp(value, '1')
      value = '';
    end
    middleText = [' ', signChar(middle), ' ', value, variable];
  end
  if isInverse
    if strcmp(last, '1')
      last = '';
    end
    txt = ['(1', middleText, ' + ', last, variable(1), '^-2)'];
  else
    txt = ['(', variable, '^2', middleText, ' + ', last, ')'];
  end
end
%=============================================================================
function partner = findConjugate(roots, used, r, tol)
  partner = 0;
  for j = 1:numel(roots)
    if used(j)
      continue
    end
    if abs(roots(j) - conj(r)) <= tol
      partner = j;
      return
    end
  end
end
%=============================================================================
function str = groupAndJoinFactors(factors)
  uniqueFactors = {};
  counts = [];
  for i = 1:numel(factors)
    idx = find(strcmp(uniqueFactors, factors{i}), 1);
    if isempty(idx)
      uniqueFactors{end + 1} = factors{i};
      counts(end + 1) = 1;
    else
      counts(idx) = counts(idx) + 1;
    end
  end
  str = '';
  for i = 1:numel(uniqueFactors)
    piece = uniqueFactors{i};
    if counts(i) > 1
      piece = [piece, '^', num2str(counts(i))];
    end
    if isempty(str)
      str = piece;
    else
      str = [str, ' ', piece];
    end
  end
end
%=============================================================================
function c = signChar(value)
  if value < 0
    c = '-';
  else
    c = '+';
  end
end
%=============================================================================
