%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% options of the conversion of a model from continuous to discrete time
% opts = c2dOptions('Method', 'tustin', 'PrewarpFrequency', 3)
classdef c2dOptions
  properties
    Method = 'zoh'
    PrewarpFrequency = 0
    DelayModeling = 'delay'
    FitOrder = 'auto'
    ThiranOrder = 0
  end

  methods
    function obj = c2dOptions(varargin)
      if mod(nargin, 2) ~= 0
        error('Nelson:control_system:optionPairs', 'Options must be given as pairs of names and values.');
      end
      for k = 1:2:nargin
        obj.(optionName(varargin{k})) = varargin{k + 1};
      end
    end

    function obj = set.Method(obj, value)
      obj.Method = choice('Method', value, {'zoh', 'foh', 'impulse', 'tustin', 'matched', 'least-squares', 'damped'});
    end

    function obj = set.DelayModeling(obj, value)
      obj.DelayModeling = choice('DelayModeling', value, {'delay', 'state'});
    end

    function obj = set.PrewarpFrequency(obj, value)
      if ~isRealScalar(value) || value < 0
        raiseInvalidOption('PrewarpFrequency', 'nonnegative scalar');
      end
      obj.PrewarpFrequency = double(value);
    end

    function obj = set.FitOrder(obj, value)
      if ischar(value) || isStringScalar(value)
        obj.FitOrder = choice('FitOrder', value, {'auto'});
        return
      end
      obj.FitOrder = wholeNumber('FitOrder', value);
    end

    function obj = set.ThiranOrder(obj, value)
      obj.ThiranOrder = wholeNumber('ThiranOrder', value);
    end
  end
end
%=============================================================================
function name = optionName(name)
  if ~ischar(name) && ~isStringScalar(name)
    error('Nelson:control_system:optionPairs', 'Options must be given as pairs of names and values.');
  end
  names = {'Method', 'PrewarpFrequency', 'DelayModeling', 'FitOrder', 'ThiranOrder', 'FractDelayApproxOrder'};
  found = find(strncmpi(names, char(name), max(strlength(name), 1)));
  if numel(found) ~= 1
    error('Nelson:control_system:unknownOption', 'Unknown option: %s.', char(name));
  end
  name = names{min(found, 5)};
end
%=============================================================================
function value = choice(name, value, values)
  found = [];
  if (ischar(value) && ~isempty(value)) || (isStringScalar(value) && strlength(value) > 0)
    found = find(strncmpi(values, char(value), strlength(value)));
  end
  if numel(found) ~= 1
    raiseInvalidOption(name, strjoin(strcat('''', values, ''''), ', '));
  end
  value = values{found};
end
%=============================================================================
function value = wholeNumber(name, value)
  if ~isRealScalar(value) || value < 0 || value ~= fix(value)
    raiseInvalidOption(name, 'nonnegative integer');
  end
  value = double(value);
end
%=============================================================================
function res = isRealScalar(value)
  res = isnumeric(value) && isreal(value) && isscalar(value) && isfinite(value);
end
%=============================================================================
function raiseInvalidOption(name, expected)
  error('Nelson:control_system:invalidOptionValue', 'Invalid value for the option %s: %s expected.', name, expected);
end
%=============================================================================
