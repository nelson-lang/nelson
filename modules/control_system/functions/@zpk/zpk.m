%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
classdef zpk < lti
  properties (Dependent)
    Z
    P
    K
    DisplayFormat
    Numerator
    Denominator
    Variable
    IODelay
  end

  properties (Hidden)
    ZValue = {[]}
    PValue = {[]}
    KValue = []
    DisplayFormatValue = 'roots'
    VariableValue = 's'
    IODelayValue = 0
  end

  methods
    function obj = zpk(varargin)
      nargoutchk(0, 1);
      if nargin == 0
        return
      end
      [dataArgs, propertyArgs] = splitConstructorArguments(varargin);
      if lti.isModelArray(dataArgs{:})
        obj = lti.mapModels(@zpk, varargin{:});
        return
      end
      if any(cellfun(@(x) ~isa(x, 'lti') && ndims(x) > 2, dataArgs))
        obj = applyPropertyPairs(lti.arrayFromPages('zpk', dataArgs), propertyArgs);
        return
      end
      if ~isempty(propertyArgs) && ~isempty(dataArgs) && islti(dataArgs{1})
        error('Nelson:control_system:conversionOption', 'Properties cannot be set when converting a model. Use set instead.');
      end
      obj = constructZeroPoleGain(obj, dataArgs);
      obj = applyPropertyPairs(obj, propertyArgs);
    end

    function value = get.Z(obj)
      value = obj.ZValue;
    end

    function obj = set.Z(obj, value)
      obj.ZValue = normalizeRootCell(value);
    end

    function value = get.P(obj)
      value = obj.PValue;
    end

    function obj = set.P(obj, value)
      obj.PValue = normalizeRootCell(value);
    end

    function value = get.K(obj)
      value = obj.KValue;
    end

    function obj = set.K(obj, value)
      if ~isnumeric(value)
        error('Nelson:control_system:invalidType', '%s expected.', 'numeric gain');
      end
      obj.KValue = double(value);
    end

    function value = get.Numerator(obj)
      [num, ~] = zpkExpandNumeratorDenominator(obj);
      value = num;
    end

    function value = get.Denominator(obj)
      [~, den] = zpkExpandNumeratorDenominator(obj);
      value = den;
    end

    function value = get.DisplayFormat(obj)
      value = obj.DisplayFormatValue;
    end

    function obj = set.DisplayFormat(obj, value)
      value = lti.validateTextScalar('DisplayFormat', value);
      supported = {'roots', 'frequency', 'time constant'};
      isMatch = strncmpi(supported, value, length(value));
      if sum(isMatch) ~= 1
        error('Nelson:control_system:invalidDisplayFormat', '%s expected.', "'roots', 'frequency' or 'time constant'");
      end
      obj.DisplayFormatValue = supported{isMatch};
    end

    function value = get.IODelay(obj)
      value = lti.expandDelay(obj.IODelayValue, [size(obj, 1), size(obj, 2)]);
    end

    function obj = set.IODelay(obj, value)
      obj.IODelayValue = lti.validateDelay(value, [size(obj, 1), size(obj, 2)], obj.TsValue);
    end

    function value = get.Variable(obj)
      value = obj.VariableValue;
    end

    function obj = set.Variable(obj, value)
      obj.VariableValue = lti.validateVariable(obj, value);
    end
  end

  methods (Hidden)
    sys = assignChannels(sys, outputs, inputs, value)
    sys = assignProperty(sys, name, value)
    sys = closeLoopData(left, right, sgn, Ts)
    sys = conjugateCoefficients(sys)
    sys = conjugateData(sys)
    sys = inverseData(sys)
    tf = isZeroChannel(sys)
    sys = joinData(left, right, operation, Ts)
    sys = negateData(sys)
    sys = selectChannels(sys, outputs, inputs)
    sys = transposeData(sys)
    terms = channelTerms(sys)
  end

  methods (Static, Hidden)
    sys = fromTerms(terms, Ts)
    rules = termRules()
  end
end
%=============================================================================
function [dataArgs, propertyArgs] = splitConstructorArguments(args)
  propertyStart = length(args) + 1;
  if isempty(args)
    dataArgs = {};
    propertyArgs = {};
    return
  end
  if isVariableName(args{1})
    if length(args) >= 2 && isnumeric(args{2})
      propertyStart = 3;
    else
      propertyStart = 2;
    end
  else
    for k = 2:length(args)
      if isTextScalar(args{k})
        propertyStart = k;
        break
      end
    end
  end
  dataArgs = args(1:propertyStart - 1);
  propertyArgs = args(propertyStart:end);
end
%=============================================================================
function obj = constructZeroPoleGain(obj, args)
  switch length(args)
    case 0
      return
    case 1
      obj = zpkOneArgument(obj, args{1});
    case 3
      obj = zpkFromZPK(obj, args{1}, args{2}, args{3}, 0);
    case 4
      obj = zpkFromZPK(obj, args{1}, args{2}, args{3}, args{4});
    otherwise
      error('Nelson:control_system:wrongNumberOfArguments', 'Wrong number of input arguments.');
  end
end
%=============================================================================
function obj = zpkOneArgument(obj, value)
  if islti(value)
    if isa(value, 'zpk')
      obj = value;
    elseif isa(value, 'tf') || isa(value, 'ss')
      obj = ltiToZpk(obj, value);
    else
      error('Nelson:control_system:invalidType', '%s expected.', 'Supported LTI model')
    end
    return
  end
  if isVariableName(value)
    obj = zpkVariable(obj, value);
    return
  end
  if ~isnumeric(value)
    error('Nelson:control_system:invalidType', '%s expected.', 'numeric value');
  end
  obj = zpkStaticGain(obj, value);
end
%=============================================================================
function obj = zpkVariable(obj, value, Ts)
  value = lti.validateTextScalar('Variable', value);
  if nargin < 3
    if any(strcmp(value, {'z', 'q'}))
      Ts = -1;
    else
      Ts = 0;
    end
  end
  Ts = lti.validateSampleTime(Ts);
  obj.Z = {0};
  obj.P = {zeros(0, 1)};
  obj.K = 1;
  obj.Ts = Ts;
  obj.Variable = value;
end
%=============================================================================
function obj = zpkStaticGain(obj, value)
  obj.Z = repmat({zeros(0, 1)}, size(value));
  obj.P = repmat({zeros(0, 1)}, size(value));
  obj.K = value;
  obj.Variable = 's';
  obj.Ts = 0;
end
%=============================================================================
function obj = zpkFromZPK(obj, z, p, k, Ts)
  Ts = lti.validateSampleTime(Ts);
  if ~isnumeric(k)
    error('Nelson:control_system:invalidType', '%s expected.', 'numeric gain');
  end
  if isempty(k) && ~iscell(z)
    error('Nelson:control_system:emptyCoefficients', 'Coefficients cannot be empty.');
  end
  obj.Z = z;
  obj.P = p;
  obj.K = double(k);
  if isscalar(obj.ZValue)
    obj.ZValue = repmat(obj.ZValue, size(k));
  end
  if isscalar(obj.PValue)
    obj.PValue = repmat(obj.PValue, size(k));
  end
  if ~isequal(size(obj.Z), size(k)) || ~isequal(size(obj.P), size(k))
    error('Nelson:control_system:zpkSizes', 'Zeros, poles and gains must have the same number of outputs and inputs.');
  end
  obj.Ts = Ts;
  if Ts == 0
    obj.Variable = 's';
  else
    obj.Variable = 'z';
  end
end
%=============================================================================
function obj = ltiToZpk(obj, sysIn)
  tfSys = tf(sysIn);
  numerators = tfSys.Numerator;
  denominators = tfSys.Denominator;
  z = cell(size(numerators));
  p = cell(size(numerators));
  k = zeros(size(numerators));
  for i = 1:numel(numerators)
    [z{i}, p{i}, k(i)] = zeroPoleGainOf(numerators{i}, denominators{i});
  end
  obj.Z = z;
  obj.P = p;
  obj.K = k;
  obj.Ts = tfSys.Ts;
  obj.Variable = tfSys.Variable;
  obj = lti.copyModelMetadata(obj, tfSys);
end
%=============================================================================
function [z, p, k] = zeroPoleGainOf(num, den)
  z = cleanupNumeric(reshape(roots(num), [], 1));
  p = cleanupNumeric(reshape(roots(den), [], 1));
  firstNum = num(find(num ~= 0, 1));
  firstDen = den(find(den ~= 0, 1));
  if isempty(firstNum)
    k = 0;
  else
    k = cleanupNumeric(firstNum / firstDen);
  end
  if k == 0
    p = zeros(0, 1);
  end
end
%=============================================================================
function tf = isVariableName(value)
  tf = false;
  if isTextScalar(value)
    value = char(value);
    tf = any(strcmp(value, {'s', 'p', 'z', 'q'}));
  end
end
%=============================================================================
function tf = isTextScalar(value)
  tf = ischar(value) || isStringScalar(value);
end
%=============================================================================
function c = normalizeRootCell(value)
  if isnumeric(value)
    c = {value(:)};
  elseif iscell(value)
    c = cell(size(value));
    for i = 1:numel(value)
      v = value{i};
      if ~isnumeric(v)
        error('Nelson:control_system:invalidType', '%s expected.', 'numeric roots');
      end
      c{i} = v(:);
    end
  else
    error('Nelson:control_system:invalidType', '%s expected.', 'numeric or cell array of roots');
  end
end
%=============================================================================
function [num, den] = zpkExpandNumeratorDenominator(obj)
  z = obj.ZValue;
  p = obj.PValue;
  k = obj.KValue;
  if isempty(k)
    num = cell(size(k));
    den = cell(size(k));
    return
  end
  num = cell(size(z));
  den = cell(size(z));
  for i = 1:numel(z)
    gain = k(min(i, numel(k)));
    numerator = cleanupNumeric(gain * poly(z{i}(:).'));
    denominator = cleanupNumeric(poly(p{i}(:).'));
    [numerator, denominator] = arrangeVectors(numerator, denominator);
    num{i} = numerator;
    den{i} = denominator;
  end
end
%=============================================================================
function [v1, v2] = arrangeVectors(v1, v2)
  v1 = v1(:)';
  v2 = v2(:)';
  lenV1 = length(v1);
  lenV2 = length(v2);
  if lenV2 > lenV1
    v1 = [zeros(1, lenV2 - lenV1), v1];
  elseif lenV2 < lenV1
    v2 = [zeros(1, lenV1 - lenV2), v2];
  end
end
%=============================================================================
function value = cleanupNumeric(value)
  if ~isreal(value)
    scale = max([1, abs(value(:)).']);
    if all(abs(imag(value(:))) <= 1e-10 * scale)
      value = real(value);
    end
  end
end
%=============================================================================
