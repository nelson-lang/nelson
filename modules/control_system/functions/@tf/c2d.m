%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function varargout = c2d(varargin)
  % Convert model from continuous to discrete time
  % sysd = c2d(sysc, Ts)
  % sysd = c2d(sysc, Ts, method)
  % sysd = c2d(sysc, Ts, 'prewarp', W)
  % sysd = c2d(sysc, Ts, options)
  % [sysd, G] = c2d(...), where G is empty because the model has no state
  if lti.isModelArray(varargin{:})
    varargout = lti.mapOutputs(nargout, @c2d, varargin);
    return
  end

  narginchk(2, 4);
  nargoutchk(0, 2);
  sys = varargin{1};

  if ~isct(sys)
    error('Nelson:control_system:invalidType', '%s expected.', 'Continuous model');
  end
  Ts = varargin{2};
  mustBeNumeric(Ts, 2);
  if ~isscalar(Ts);
    error('Nelson:control_system:wrongSize', 'Wrong size for argument #%d: %s expected.', 2, 'scalar');
  end
  if (Ts < 0)
    error('Nelson:control_system:invalidSampleTime', 'Ts must be finite positive scalar.');
  end
  [method, ~, options] = lti.conversionMethod(varargin, true);
  if isa(varargin{end}, 'c2dOptions')
    % the delays of each channel are read back from the converted model
    varargin{end}.DelayModeling = 'delay';
  end
  if (method == 'M' || method == 'L') && ~issiso(sys)
    error('Nelson:control_system:invalidType', '%s expected.', 'SISO LTI model');
  end

  total = lti.channelDelays(sys);
  model = lti.undelayed(sys);
  terms = channelTerms(sys);
  delays = zeros(size(total));
  if method == 'M'
    result = c2d(zpk(model), Ts, 'matched');
    terms = channelTerms(tf(result));
    [terms, delays] = approximateDelays(terms, total / Ts, options.ThiranOrder);
  elseif method == 'L'
    [num, den] = lti.fitDiscreteTerm(model, Ts, options.FitOrder);
    [terms, delays] = approximateDelays({{num, den}}, total / Ts, options.ThiranOrder);
  else
    isBilinear = method == 'T' || method == 'P';
    for k = 1:numel(terms)
      channel = ss(tf(terms{k}{1}, terms{k}{2}));
      if ~isBilinear
        channel.InputDelay = total(k);
      end
      channel = c2d(channel, varargin{2:end});
      delays(k) = channel.InputDelay;
      channel.InputDelay = 0;
      converted = tf(channel);
      numerator = converted.Numerator{1};
      denominator = converted.Denominator{1};
      if ~isempty(channel.InternalDelay) && numerator(1) == 0 && denominator(end) == 0
        % the pole at zero of the previous input is a delay of one sample
        denominator = denominator(1:end - 1);
        numerator = numerator(2:end);
        delays(k) = delays(k) + 1;
      end
      terms{k} = {numerator, denominator};
    end
    if isBilinear
      [terms, delays] = approximateDelays(terms, total / Ts, options.ThiranOrder);
    end
  end

  inputDelay = min(floor(sys.InputDelay / Ts + 1e-10), min(delays, [], 1).');
  sysd = lti.copyModelMetadata(tf.fromTerms(terms, Ts), sys);
  sysd.TsValue = Ts;
  sysd.VariableValue = 'z';
  sysd.InputDelayValue = 0;
  sysd.OutputDelayValue = 0;
  sysd.IODelayValue = 0;
  sysd.InputDelay = inputDelay;
  sysd.IODelay = delays - inputDelay.';
  varargout{1} = sysd;
  varargout{2} = [];
end
%=============================================================================
function [terms, delays] = approximateDelays(terms, samples, order)
  % whole delays, the fractional parts being rounded or replaced by all-pass filters
  delays = zeros(size(samples));
  for k = 1:numel(terms)
    [num, den, delays(k)] = lti.fractionalDelay(samples(k), order);
    if ~isscalar(den)
      terms{k} = {conv(terms{k}{1}, num), conv(terms{k}{2}, den)};
    end
  end
end
%=============================================================================
