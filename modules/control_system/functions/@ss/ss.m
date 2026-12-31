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
classdef ss < lti
  properties
    A = []
    B = []
    C = []
    D = []
    E = []
    Offsets = []
    Scaled = false
  end

  properties (Dependent)
    StateName
    StatePath
    StateUnit
    InternalDelay
  end

  properties (Hidden, Dependent)
    IODelay
  end

  properties (Hidden)
    StateNameValue = {}
    StatePathValue = {}
    StateUnitValue = {}
    InternalDelayValue = zeros(0, 1)
    DelayForm = []
  end

  methods
    function obj = ss(varargin)
      nargoutchk(0, 1);
      if nargin == 0
        return
      end
      [dataArgs, propertyArgs] = splitConstructorArguments(varargin);
      if lti.isModelArray(dataArgs{:})
        obj = lti.mapModels(@ss, varargin{:});
        return
      end
      if any(cellfun(@(x) ~isa(x, 'lti') && ndims(x) > 2, dataArgs))
        obj = applyPropertyPairs(lti.arrayFromPages('ss', dataArgs), propertyArgs);
        return
      end
      if islti(dataArgs{1}) && ~isempty(propertyArgs)
        obj = convertWithOption(dataArgs{1}, propertyArgs);
        return
      end
      obj = constructStateSpace(obj, dataArgs);
      obj = applyPropertyPairs(obj, propertyArgs);
    end

    function value = get.StateName(obj)
      value = lti.channelText(obj, 'StateName', obj.StateNameValue);
    end

    function obj = set.StateName(obj, value)
      obj.StateNameValue = lti.validateChannelText(obj, 'StateName', value);
    end

    function value = get.StatePath(obj)
      value = lti.channelText(obj, 'StatePath', obj.StatePathValue);
    end

    function obj = set.StatePath(obj, value)
      obj.StatePathValue = lti.validateChannelText(obj, 'StatePath', value);
    end

    function value = get.StateUnit(obj)
      value = lti.channelText(obj, 'StateUnit', obj.StateUnitValue);
    end

    function obj = set.StateUnit(obj, value)
      obj.StateUnitValue = lti.validateChannelText(obj, 'StateUnit', value);
    end

    function value = get.InternalDelay(obj)
      value = obj.InternalDelayValue;
    end

    function obj = set.InternalDelay(obj, value)
      count = numel(obj.InternalDelayValue);
      if ~isnumeric(value) || numel(value) ~= count
        error('Nelson:control_system:internalDelayCount', 'The number of internal delays cannot be changed.');
      end
      if count > 0
        obj.InternalDelayValue = lti.validateDelay(value, [count, 1], obj.TsValue);
      end
    end

    function value = get.IODelay(obj)
      [value, isExpressible] = channelDelay(obj);
      if ~isExpressible
        error('Nelson:control_system:internalDelay', ...
          'The internal delays of this model cannot be expressed as delays between inputs and outputs.');
      end
    end

    function obj = set.IODelay(obj, value)
      % reading the current value checks that it can be replaced
      current = obj.IODelay;
      value = lti.expandDelay(lti.validateDelay(value, size(current), obj.TsValue), size(current));
      obj = withMatrices(obj, obj.A, obj.B, obj.C, obj.D, obj.E, []);
      obj = withChannelDelay(obj, value);
    end
  end

  methods (Hidden)
    sys = absorbDelays(sys, inputDelay, outputDelay)
    sys = assignChannels(sys, outputs, inputs, value)
    sys = assignProperty(sys, name, value)
    [value, isExpressible] = channelDelay(sys)
    sys = closeLoopData(left, right, sgn, Ts)
    sys = conjugateCoefficients(sys)
    sys = conjugateData(sys)
    sys = closeZeroDelays(sys)
    sys = delaysAsStates(sys)
    sys = explicitForm(sys)
    sys = inverseData(sys)
    tf = isZeroChannel(sys)
    sys = joinData(left, right, operation, Ts)
    sys = joinWithMaps(left, right, inputMap, feedbackMap, outputMap, Ts)
    sys = negateData(sys)
    sys = removeIsolatedStates(sys)
    [Y, X] = simulate(sys, U, T, x, method)
    sys = selectChannels(sys, outputs, inputs)
    sys = transposeData(sys)
    [A, B, C, D, E, delays] = fullMatrices(sys)
    sys = withChannelDelay(sys, value)
    sys = withMatrices(sys, A, B, C, D, E, delays)
  end

  methods (Static, Hidden)
    [A, B, C, D, E] = interconnect(A, B, C, D, E, inputMap, feedbackMap, outputMap)
  end
end
%=============================================================================
function [dataArgs, propertyArgs] = splitConstructorArguments(args)
  propertyStart = length(args) + 1;
  for k = 1:length(args)
    if isTextScalar(args{k})
      propertyStart = k;
      break
    end
  end
  dataArgs = args(1:propertyStart - 1);
  propertyArgs = args(propertyStart:end);
end
%=============================================================================
function obj = constructStateSpace(obj, args)
  switch length(args)
    case 0
      return
    case 1
      obj = ssOneArgument(obj, args{1});
    case 4
      obj = ssFromABCD(obj, args{1}, args{2}, args{3}, args{4}, 0);
    case 5
      obj = ssFromABCD(obj, args{1}, args{2}, args{3}, args{4}, args{5});
    otherwise
      error('Nelson:control_system:wrongNumberOfArguments', 'Wrong number of input arguments.');
  end
end
%=============================================================================
function obj = ssOneArgument(obj, value)
  if islti(value)
    if isa(value, 'ss')
      obj = value;
    elseif isa(value, 'tf')
      obj = tfToSs(value);
    elseif isa(value, 'zpk')
      obj = tfToSs(value);
    else
      error('Nelson:control_system:invalidType', '%s expected.', 'Supported LTI model')
    end
    return
  end
  if ~isnumeric(value)
    error('Nelson:control_system:invalidType', '%s expected.', 'Numeric matrix');
  end
  obj = ssStaticGain(obj, value);
end
%=============================================================================
function obj = ssFromABCD(obj, A, B, C, D, Ts)
  Ts = lti.validateSampleTime(Ts);
  obj = ssABCD(obj, A, B, C, D, Ts);
end
%=============================================================================
function obj = ssStaticGain(obj, value)
  obj.B = zeros(0, size(value, 2));
  obj.C = zeros(size(value, 1), 0);
  obj.D = double(full(value));
end
%=============================================================================
function obj = tfToSs(sysIn)
  [A, B, C, D, E] = lti.realizeChannels(sysIn);
  obj = ss();
  obj.TsValue = sysIn.Ts;
  obj = withMatrices(obj, A, B, C, D, E, []);
  obj = lti.copyModelMetadata(obj, sysIn);
end
%=============================================================================
function obj = convertWithOption(sysIn, options)
  options = cellfun(@convertStringsToChars, options, 'UniformOutput', false);
  if ~isscalar(options) || ~any(strncmp({'explicit', 'minimal'}, options{1}, 3)) || numel(options{1}) < 3
    error('Nelson:control_system:conversionOption', 'Properties cannot be set when converting a model. Use set instead.');
  end
  obj = ss(sysIn);
  if strncmp(options{1}, 'min', 3)
    obj = removeIsolatedStates(obj);
    return
  end
  [isProper, obj] = isproper(obj);
  if ~isProper
    error('Nelson:control_system:explicitForm', 'The model has no explicit form because it is not proper.');
  end
end
%=============================================================================
function obj = ssABCD(obj, A, B, C, D, Ts)
  [A, B, C, D, Ts] = adaptABCD(A, B, C, D, Ts);
  msg = checkABCDELocal(A, B, C, D);
  if ~isempty(msg)
    error(msg.identifier, msg.message);
  end
  obj.A = A;
  obj.B = B;
  obj.C = C;
  obj.D = D;
  obj.Ts = Ts;
end
%=============================================================================
function [A, B, C, D, Ts] = adaptABCD(A, B, C, D, Ts)
  isDZero = isscalar(D) && D(1) == 0;
  if isempty(A) && isempty(B) && isempty(C)
    [m, n] = size(D);
    A = [];
    B = zeros(0, n);
    C = zeros(m, 0);
    Ts = 0;
    return
  end
  newRowCount = max(size(C, 1), size(D, 1));
  if isempty(C)
    C = eye(newRowCount, size(A, 1));
  end
  if isempty(D) || isDZero
    D = zeros(newRowCount, size(B, 2));
  end
end
%=============================================================================
function msg = checkABCDELocal(varargin)
  if nargin == 5
    E = varargin{5};
  else
    E = [];
  end
  A = varargin{1};
  B = varargin{2};
  C = varargin{3};
  D = varargin{4};
  [mA, nA] = size(A);
  [mB, nB] = size(B);
  [mC, nC] = size(C);
  [mD, nD] = size(D);
  [mE, nE] = size(E);
  msg.message = '';
  msg.identifier = '';
  msg = msg(zeros(0, 1));
  if mA ~= nA
    msg.message = sprintf(_('%s must be square.'), 'Matrix A');
    msg.identifier = 'Nelson:expectedSquare';
    return
  end
  if mB ~= mA
    msg.message = sprintf(_('The number of rows in matrices %s and %s must be equal.'), 'A', 'B');
    msg.identifier = 'Nelson:control_system:AAndBNumRowsMismatch';
    return
  end
  if nC ~= nA
    msg.message = sprintf(_('Matrices %s and %s should have an identical number of columns.'), 'A', 'C');
    msg.identifier = 'Nelson:control_system:AAndCNumColumnsMismatch';
    return
  end
  if nB ~= nD
    msg.message = sprintf(_('Matrices %s and %s should have an identical number of columns.'), 'B', 'D');
    msg.identifier = 'Nelson:control_system:BAndDNumColumnsMismatch';
    return
  end
  if mC ~= mD
    msg.message = sprintf(_('The number of rows in matrices %s and %s must be equal.'), 'C', 'D');
    msg.identifier = 'Nelson:control_system:CAndDNumRowsMismatch';
    return
  end
  if ~isempty(E) && (mA ~= mE || nA ~= nE)
    msg.message = sprintf(_('Matrices %s and %s should have an identical size.'), 'A', 'E');
    msg.identifier = 'Nelson:control_system:AAndESizeMismatch';
  end
end
%=============================================================================
function tf = isTextScalar(value)
  tf = ischar(value) || isStringScalar(value);
end
