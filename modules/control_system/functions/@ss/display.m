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
    disp(['  ', _('Empty state-space model.')]);
    lti.displaySeparator();
    return
  end
  [outputCount, inputCount] = size(sys);
  states = labels(sys.StateName, 'x', size(sys.A, 1));
  inputs = labels(sys.InputName, 'u', inputCount);
  outputs = labels(sys.OutputName, 'y', outputCount);
  displayMatrix(sys.A, 'A', states, states);
  displayMatrix(sys.B, 'B', states, inputs);
  displayMatrix(sys.C, 'C', outputs, states);
  displayMatrix(sys.D, 'D', outputs, inputs);
  displayMatrix(sys.E, 'E', states, states);
  timeUnit = sys.TimeUnit;
  if sys.Ts ~= 0
    timeUnit = _('sampling periods');
  end
  if any(sys.InputDelay) || any(sys.OutputDelay)
    displayDelays(_('Input delays (%s): %s'), sys.InputDelay, timeUnit);
    displayDelays(_('Output delays (%s): %s'), sys.OutputDelay, timeUnit);
    lti.displaySeparator();
  end
  if ~isempty(sys.InternalDelay)
    disp(['  ', _('(values computed with all internal delays set to zero)')]);
    lti.displaySeparator();
    displayDelays(_('Internal delays (%s): %s'), sys.InternalDelay, timeUnit);
    lti.displaySeparator();
  end
  if nargin > 2
    return
  end
  if isempty(sys.Offsets)
    displayFooter(sys, _('Continuous-time state-space model.'), _('Discrete-time state-space model.'));
  else
    displayFooter(sys, _('Continuous-time state-space model with offsets.'), ...
      _('Discrete-time state-space model with offsets.'));
  end
end
%=============================================================================
function displayDelays(title, delays, timeUnit)
  if any(delays)
    values = arrayfun(@(x) sprintf('%.4g', x), delays(:).', 'UniformOutput', false);
    disp(['  ', sprintf(title, timeUnit, strjoin(values, '  '))]);
  end
end
%=============================================================================
function names = labels(names, prefix, count)
  % name of each channel or state, and its number when it has no name
  for k = 1:count
    if k > numel(names) || isempty(names{k})
      names{k} = [prefix, int2str(k)];
    end
  end
end
%=============================================================================
function displayMatrix(M, name, rows, columns)
  if isempty(M)
    return
  end
  if any(size(M) > 50)
    disp(['  ', name, ' = ', sprintf('[%dx%d]', size(M, 1), size(M, 2))]);
    lti.displaySeparator();
    return
  end
  disp(['  ', name, ' = ']);
  values = arrayfun(@valueText, M, 'UniformOutput', false);
  rowWidth = max(cellfun(@length, rows));
  width = max(cellfun(@length, [values(:); columns(:)]));
  disp([repmat(' ', 1, 3 + rowWidth), rowText(columns, width)]);
  for i = 1:size(M, 1)
    label = rows{i};
    disp(['   ', label, repmat(' ', 1, rowWidth - length(label)), rowText(values(i, :), width)]);
  end
  lti.displaySeparator();
end
%=============================================================================
function txt = rowText(values, width)
  cells = cellfun(@(x) ['  ', repmat(' ', 1, width - length(x)), x], values, 'UniformOutput', false);
  txt = [cells{:}];
end
%=============================================================================
function txt = valueText(value)
  txt = sprintf('%.4g', real(value) + 0);
  if imag(value) ~= 0
    txt = [txt, sprintf('%+.4gi', imag(value))];
  end
end
%=============================================================================
