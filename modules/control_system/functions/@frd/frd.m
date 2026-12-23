%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% frd holds the frequency response of a model, measured or computed at some frequencies
classdef frd < lti
  properties (Dependent)
    ResponseData
    IODelay
    Frequency
    FrequencyUnit
  end

  properties (Hidden)
    ResponseValue = zeros(0, 0, 0)
    FrequencyValue = zeros(0, 1)
    FrequencyUnitValue = 'rad/TimeUnit'
    IODelayValue = 0
    % not used by the data: read by the code shared with the other models
    VariableValue = 's'
  end

  methods
    function obj = frd(varargin)
      % f = frd(response, frequency)
      % f = frd(response, frequency, Ts)
      % f = frd(sys, frequency)
      % f = frd(sys, frequency, frequencyUnit)
      nargoutchk(0, 1);
      if nargin == 0
        return
      end
      if isa(varargin{1}, 'lti')
        obj = fromModel(varargin{:});
        return
      end
      obj = fromResponse(obj, varargin);
    end

    function value = get.ResponseData(obj)
      value = obj.ResponseValue;
    end

    function obj = set.ResponseData(obj, value)
      obj.ResponseValue = checkResponse(value, numel(obj.FrequencyValue));
    end

    function value = get.Frequency(obj)
      value = obj.FrequencyValue;
    end

    function obj = set.Frequency(obj, value)
      value = checkFrequency(value);
      checkPointCount(numel(value), numel(obj.FrequencyValue));
      [obj.FrequencyValue, order] = sort(value);
      obj.ResponseValue = obj.ResponseValue(:, :, order);
    end

    function value = get.FrequencyUnit(obj)
      value = obj.FrequencyUnitValue;
    end

    function obj = set.FrequencyUnit(obj, value)
      obj.FrequencyUnitValue = frd.unitName(value);
    end

    function value = get.IODelay(obj)
      value = lti.expandDelay(obj.IODelayValue, [size(obj, 1), size(obj, 2)]);
    end

    function obj = set.IODelay(obj, value)
      obj.IODelayValue = lti.validateDelay(value, [size(obj, 1), size(obj, 2)], obj.TsValue);
    end

    res = abs(sys)
    res = absorbDelay(sys)
    res = angle(sys)
    varargout = bode(sys, varargin)
    sys = chgFreqUnit(sys, unit)
    dc = dcgain(sys)
    sys = fcat(varargin)
    sys = fdel(sys, w)
    res = fnorm(sys)
    [H, w, Ts] = frdata(sys, option)
    [H, w] = freqresp(sys, w, unit)
    sys = fselect(sys, varargin)
    res = imag(sys)
    res = interp(sys, w)
    res = isequal(varargin)
    res = isequalto(varargin)
    res = isproper(sys, option)
    res = isreal(sys)
    res = isstatic(sys)
    varargout = nyquist(sys, w)
    res = pade(sys, varargin)
    res = real(sys)

    function varargout = pole(varargin)
      raiseNotSupported('pole');
    end

    function varargout = zero(varargin)
      raiseNotSupported('zero');
    end

    function varargout = tzero(varargin)
      raiseNotSupported('tzero');
    end

    function varargout = damp(varargin)
      raiseNotSupported('damp');
    end

    function varargout = pzmap(varargin)
      raiseNotSupported('pzmap');
    end

    function varargout = rlocus(varargin)
      raiseNotSupported('rlocus');
    end

    function varargout = minreal(varargin)
      raiseNotSupported('minreal');
    end

    function varargout = balreal(varargin)
      raiseNotSupported('balreal');
    end

    function varargout = gram(varargin)
      raiseNotSupported('gram');
    end

    function varargout = hsvd(varargin)
      raiseNotSupported('hsvd');
    end

    function varargout = order(varargin)
      raiseNotSupported('order');
    end

    function varargout = evalfr(varargin)
      raiseNotSupported('evalfr');
    end

    function varargout = isstable(varargin)
      raiseNotSupported('isstable');
    end

    function varargout = conj(varargin)
      raiseNotSupported('conj');
    end

    function varargout = step(varargin)
      raiseNotSupported('step');
    end

    function varargout = impulse(varargin)
      raiseNotSupported('impulse');
    end

    function varargout = initial(varargin)
      raiseNotSupported('initial');
    end

    function varargout = lsim(varargin)
      raiseNotSupported('lsim');
    end

    function varargout = c2d(varargin)
      raiseNotSupported('c2d');
    end

    function varargout = d2c(varargin)
      raiseNotSupported('d2c');
    end
  end

  methods (Hidden)
    sys = absorbResponseDelays(sys)
    sys = assignChannels(sys, outputs, inputs, value)
    sys = assignProperty(sys, name, value)
    sys = closeLoopData(left, right, sgn, Ts)
    sys = conjugateData(sys)
    sys = inverseData(sys)
    res = isZeroChannel(sys)
    sys = joinData(left, right, operation, Ts)
    sys = mapResponse(sys, fcn)
    sys = negateData(sys)
    sys = selectChannels(sys, outputs, inputs)
    sys = selectPoints(sys, index)
    sys = transposeData(sys)
    model = withSamePoints(sys, model)
  end

  methods (Static, Hidden)
    factor = unitFactor(unit, timeUnit)
    unit = unitName(unit)
  end
end
%=============================================================================
function obj = fromModel(sys, varargin)
  if lti.isModelArray(sys)
    obj = lti.mapModels(@frd, sys, varargin{:});
    return
  end
  if isa(sys, 'frd')
    if ~isempty(varargin) && ~(isscalar(varargin) && isequal(checkFrequency(varargin{1}), sys.FrequencyValue))
      error('Nelson:control_system:frequencyGrid', ...
        'The frequencies of this model cannot be changed here. Use interp to estimate its response at other frequencies.');
    end
    obj = sys;
    return
  end
  narginchk(2, 3);
  obj = frd();
  if nargin > 2
    obj.FrequencyUnitValue = frd.unitName(varargin{2});
  end
  obj.FrequencyValue = sort(checkFrequency(varargin{1}));
  checkDistinct(obj.FrequencyValue);
  w = obj.FrequencyValue * frd.unitFactor(obj.FrequencyUnitValue, sys.TimeUnit);
  model = sys;
  model.InputDelay = 0;
  model.OutputDelay = 0;
  if ~isa(sys, 'ss')
    model.IODelay = 0;
  end
  obj.ResponseValue = freqresp(model, w);
  obj.TsValue = abs(sys.Ts);
  obj = lti.copyModelMetadata(obj, sys);
  if ~isa(sys, 'ss')
    obj.IODelayValue = sys.IODelay;
  end
end
%=============================================================================
function obj = fromResponse(obj, args)
  narginchkValues(args);
  response = args{1};
  first = 3;
  Ts = 0;
  if numel(args) > 2 && isnumeric(args{3})
    Ts = abs(lti.validateSampleTime(args{3}));
    first = 4;
  end
  [frequency, order] = sort(checkFrequency(args{2}));
  checkDistinct(frequency);
  if isnumeric(response) && ndims(response) > 3
    obj = arrayFromResponse(response, args(2:end));
    return
  end
  response = checkResponse(response, numel(frequency));
  obj.ResponseValue = response(:, :, order);
  obj.FrequencyValue = frequency;
  obj.TsValue = Ts;
  obj = applyPropertyPairs(obj, args(first:end));
end
%=============================================================================
function narginchkValues(args)
  if numel(args) < 2
    error('Nelson:control_system:wrongNumberOfArguments', 'Wrong number of input arguments.');
  end
end
%=============================================================================
function obj = arrayFromResponse(response, args)
  sz = size(response);
  models = cell([sz(4:end), 1]);
  for k = 1:numel(models)
    models{k} = frd(response(:, :, :, k), args{:});
  end
  obj = lti.arrayOfModels(models);
end
%=============================================================================
function value = checkFrequency(value)
  if ~isnumeric(value) || ~isreal(value) || ~(isvector(value) || isempty(value)) || any(isnan(value))
    error('Nelson:control_system:invalidType', '%s expected.', 'Vector of real frequencies');
  end
  value = reshape(double(value), [], 1);
end
%=============================================================================
function checkDistinct(frequency)
  if any(diff(frequency) == 0)
    error('Nelson:control_system:repeatedFrequency', 'Each frequency can only be given once.');
  end
end
%=============================================================================
function response = checkResponse(response, count)
  if ~isnumeric(response)
    error('Nelson:control_system:invalidType', '%s expected.', 'numeric');
  end
  response = double(response);
  if isvector(response) && numel(response) == count
    response = reshape(response, 1, 1, []);
  end
  if isempty(response) && count == 0
    response = zeros(size(response, 1), size(response, 2), 0);
  end
  responseCount = size(response, 3);
  if isvector(response) && count > 1
    responseCount = numel(response);
  end
  checkPointCount(responseCount, count);
end
%=============================================================================
function checkPointCount(responseCount, count)
  if responseCount ~= count
    error('Nelson:control_system:responseSize', ...
      'One response is expected for each frequency: %d responses for %d frequencies.', responseCount, count);
  end
end
%=============================================================================
function raiseNotSupported(name)
  error('Nelson:control_system:frequencyDataOnly', ...
    'The function %s does not support models made of frequency response data.', name);
end
%=============================================================================
