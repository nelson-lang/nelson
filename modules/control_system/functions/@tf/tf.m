%=============================================================================
% Copyright (c) 2017 September Daniel Mårtensson (Swedish Embedded Control Systems Toolbox)
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
classdef tf < lti
  properties (Dependent)
    Numerator
    Denominator
    Variable
    IODelay
  end

  properties (Hidden)
    NumeratorValue = {}
    DenominatorValue = {}
    VariableValue = 's'
    IODelayValue = 0
  end

  methods
    function obj = tf(varargin)
      nargoutchk(0, 1);
      if nargin == 0
        return
      end
      [dataArgs, propertyArgs] = splitConstructorArguments(varargin);
      if lti.isModelArray(dataArgs{:})
        obj = lti.mapModels(@tf, varargin{:});
        return
      end
      if any(cellfun(@(x) ~isa(x, 'lti') && ndims(x) > 2, dataArgs))
        obj = applyPropertyPairs(lti.arrayFromPages('tf', dataArgs), propertyArgs);
        return
      end
      if ~isempty(propertyArgs) && ~isempty(dataArgs) && islti(dataArgs{1})
        obj = convertWithOption(dataArgs{1}, propertyArgs);
        return
      end
      obj = constructTransferFunction(obj, dataArgs, requestedVariable(propertyArgs));
      obj = applyPropertyPairs(obj, propertyArgs);
    end

    function value = get.Numerator(obj)
      value = obj.NumeratorValue;
    end

    function obj = set.Numerator(obj, value)
      if ~iscell(value)
        value = {value};
      end
      obj.NumeratorValue = value;
    end

    function value = get.Denominator(obj)
      value = obj.DenominatorValue;
    end

    function obj = set.Denominator(obj, value)
      if ~iscell(value)
        value = {value};
      end
      obj.DenominatorValue = value;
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
function obj = convertWithOption(sysIn, options)
  isMethod = isa(sysIn, 'ss') && isscalar(options) && any(strcmp(options{1}, {'inv', 'zp'}));
  if ~isa(sysIn, 'tf') && ~isMethod
    error('Nelson:control_system:conversionOption', 'Properties cannot be set when converting a model. Use set instead.');
  end
  obj = tf(sysIn);
end
%=============================================================================
function variable = requestedVariable(options)
  % the variable tells how the coefficients are ordered
  variable = '';
  for k = 1:2:numel(options) - 1
    if isTextScalar(options{k}) && strncmpi('variable', options{k}, max(1, strlength(options{k})))
      variable = char(options{k + 1});
    end
  end
end
%=============================================================================
function obj = constructTransferFunction(obj, args, variable)
  switch length(args)
    case 0
      return
    case 1
      obj = tfOneArgument(obj, args{1});
    case 2
      obj = tfTwoArguments(obj, args{1}, args{2}, variable);
    case 3
      obj = tfNumeratorDenominator(obj, args{1}, args{2}, args{3}, variable);
    otherwise
      error('Nelson:control_system:wrongNumberOfArguments', 'Wrong number of input arguments.');
  end
end
%=============================================================================
function obj = tfOneArgument(obj, value)
  if islti(value)
    if isa(value, 'tf')
      obj = value;
    elseif isa(value, 'ss')
      obj = ssToTf(value);
    elseif isa(value, 'zpk')
      obj = zpk2tf(value);
    else
      error('Nelson:control_system:invalidType', '%s expected.', 'Supported LTI model')
    end
    return
  end
  if isVariableName(value)
    obj = tfVariable(obj, value);
    return
  end
  if ~isnumeric(value)
    error('Nelson:control_system:invalidType', '%s expected.', 'numeric value');
  end
  obj = tfStaticGain(obj, value);
end
%=============================================================================
function obj = tfTwoArguments(obj, first, second, variable)
  if isVariableName(first)
    obj = tfVariable(obj, first, second);
  else
    obj = tfNumeratorDenominator(obj, first, second, 0, variable);
  end
end
%=============================================================================
function obj = tfNumeratorDenominator(obj, numerator, denominator, Ts, variable)
  if ischar(numerator) || ischar(denominator)
    error('Nelson:control_system:invalidSyntax', 'Invalid syntax.');
  end
  if (isnumeric(numerator) && isempty(numerator)) || (isnumeric(denominator) && isempty(denominator))
    error('Nelson:control_system:emptyCoefficients', 'Coefficients cannot be empty.');
  end
  Ts = lti.validateSampleTime(Ts);
  [num, den, variableName] = adjustTransferFunctionParameters(numerator, denominator, Ts);
  obj = tfConstructor(obj, num, den, Ts, variableName, variable);
end
%=============================================================================
function obj = tfStaticGain(obj, value)
  obj.Denominator = num2cell(ones(size(value)));
  obj.Numerator = num2cell(value);
  obj.Variable = 's';
  obj.Ts = 0;
end
%=============================================================================
function obj = tfVariable(obj, value, Ts)
  value = lti.validateTextScalar('Variable', value);
  if nargin < 3
    Ts = defaultSampleTimeForVariable(value);
  end
  Ts = lti.validateSampleTime(Ts);
  obj = tfConstructor(obj, [1 0], 1, Ts, value, value);
end
%=============================================================================
function Ts = defaultSampleTimeForVariable(value)
  if any(strcmp(value, {'z', 'q'}))
    Ts = -1;
  else
    Ts = 0;
  end
end
%=============================================================================
function obj = ssToTf(sysIn)
  if isstatic(sysIn)
    obj = tf(sysIn.D);
    obj = lti.copyModelMetadata(obj, sysIn);
    return
  end
  [ioDelay, isExpressible] = channelDelay(sysIn);
  if ~isExpressible
    if sysIn.Ts == 0
      error('Nelson:control_system:internalDelay', ...
        'The internal delays of this model cannot be expressed as delays between inputs and outputs.');
    end
    sysIn = delaysAsStates(sysIn);
    ioDelay = 0;
  end
  [A, B, C, D, Ts] = ssdata(sysIn);
  E = sysIn.E;
  if ~isempty(E) && rcond(E) > eps
    A = E \ A;
    B = E \ B;
    E = [];
  end
  [ny, nu] = size(D);
  numerators = cell(ny, nu);
  denominators = cell(ny, nu);
  pattern = (A ~= 0);
  for i = 1:nu
    for j = 1:ny
      if ~isempty(E)
        [numerators{j, i}, denominators{j, i}] = descriptorChannel(A, B(:, i), C(j, :), D(j, i), E);
        continue
      end
      keep = structuralStates(pattern, B(:, i), C(j, :));
      [numerators{j, i}, denominators{j, i}] = ss2tf(A(keep, keep), B(keep, i), C(j, keep), D(j, i));
    end
  end
  obj = tf(numerators, denominators, Ts);
  obj = lti.copyModelMetadata(obj, sysIn);
  obj.IODelayValue = ioDelay;
end
%=============================================================================
function [num, den] = descriptorChannel(A, b, c, d, E)
  % polynomials from determinants at points of the unit circle, as E is singular
  n = size(A, 1);
  numValues = zeros(1, n + 1);
  denValues = zeros(1, n + 1);
  for k = 1:n + 1
    pencil = exp(2i * pi * (k - 1) / (n + 1)) * E - A;
    denValues(k) = det(pencil);
    numValues(k) = det([pencil, b; -c, d]);
  end
  isRealModel = isreal(A) && isreal(b) && isreal(c) && isreal(d) && isreal(E);
  num = coefficientsFromValues(numValues, isRealModel);
  den = coefficientsFromValues(denValues, isRealModel);
end
%=============================================================================
function p = coefficientsFromValues(values, isRealModel)
  p = fliplr(fft(values) / numel(values));
  if isRealModel
    p = real(p);
  end
  p(abs(p) <= 1e-13 * max(abs(p))) = 0;
end
%=============================================================================
function keep = structuralStates(pattern, b, c)
  % Keeps states both driven by the input and seen by the output, from the nonzero pattern of A.
  driven = (b ~= 0);
  seen = (c(:) ~= 0);
  changed = true;
  while changed
    nextDriven = driven | any(pattern(:, driven), 2);
    nextSeen = seen | any(pattern(seen, :), 1)';
    changed = ~isequal(nextDriven, driven) || ~isequal(nextSeen, seen);
    driven = nextDriven;
    seen = nextSeen;
  end
  keep = find(driven & seen);
end
%=============================================================================
function [numerator, denominator, variableName] = adjustTransferFunctionParameters(numerator, denominator, Ts)
  if ~iscell(numerator)
    numerator = {numerator};
  end
  if ~iscell(denominator)
    denominator = {denominator};
  end
  if Ts == 0
    variableName = 's';
  else
    variableName = 'z';
  end
end
%=============================================================================
function obj = tfConstructor(obj, numerator, denominator, Ts, variableName, orderVariable)
  Ts = lti.validateSampleTime(Ts);
  numerator = checkFractionPart(numerator);
  denominator = checkFractionPart(denominator);
  if ~all(cellfun(@(x) isempty(x) || isvector(x), [numerator(:); denominator(:)]))
    error('Nelson:control_system:invalidType', '%s expected.', 'Row vectors of coefficients');
  end
  if isscalar(numerator)
    numerator = repmat(numerator, size(denominator));
  end
  if isscalar(denominator)
    denominator = repmat(denominator, size(numerator));
  end
  if ~isequal(size(numerator), size(denominator))
    error('Nelson:control_system:dimagree:numeratorDenominatorCompatibleSizes', ...
      'Numerator and Denominator must have compatible sizes.');
  end
  [numerator, denominator] = lti.alignCoefficients(numerator, denominator, orderVariable);
  obj.Denominator = denominator;
  obj.Numerator = numerator;
  obj.Ts = Ts;
  obj.Variable = variableName;
end
%=============================================================================
function modifiedPart = checkFractionPart(part)
  if iscell(part)
    part = part;
  elseif isnumeric(part)
    if isvector(part) || isempty(part)
      part = part(:)';
      part = {part};
    else
      error('Nelson:control_system:invalidSyntax', 'Invalid syntax.');
    end
  else
    error('Nelson:control_system:invalidSyntax', 'Invalid syntax.');
  end
  modifiedPart = part;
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
