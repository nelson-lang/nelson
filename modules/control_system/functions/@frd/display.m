%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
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
  if isempty(sys) || isempty(sys.FrequencyValue)
    disp(['  ', _('Empty frequency response model.')]);
    lti.displaySeparator();
    return
  end
  displayTables(sys);
  displayDelays(sys);
  if nargin > 2
    return
  end
  displayFooter(sys, _('Continuous-time frequency response.'), _('Discrete-time frequency response.'));
end
%=============================================================================
function displayTables(sys)
  [ny, nu] = size(sys);
  inputs = sys.InputName;
  outputs = sys.OutputName;
  isNamed = ~isempty(inputs{1}) || ~isempty(outputs{1});
  unit = strrep(sys.FrequencyUnitValue, 'TimeUnit', shortUnit(sys.TimeUnitValue));
  first = column(['Frequency(', unit, ')'], columnText(sys.FrequencyValue));
  for j = 1:nu
    header = {_('Response')};
    if ny * nu > 1 || isNamed
      header = outputs;
      for i = find(cellfun(@isempty, outputs)).'
        header{i} = sprintf(_('output %d'), i);
      end
      if isempty(inputs{j})
        disp(['  ', sprintf(_('From input %d to:'), j)]);
      else
        disp(['  ', sprintf(_('From input "%s" to:'), inputs{j})]);
      end
      lti.displaySeparator();
    end
    lines = cellfun(@(x) ['    ', x, '  '], first, 'UniformOutput', false);
    for i = 1:ny
      lines = strcat(lines, {'  '}, column(header{i}, columnText(reshape(sys.ResponseValue(i, j, :), [], 1))));
    end
    for k = 1:numel(lines)
      disp(lines{k});
    end
    lti.displaySeparator();
  end
end
%=============================================================================
function txt = shortUnit(timeUnit)
  txt = 's';
  if ~strcmp(timeUnit, 'seconds')
    txt = timeUnit(1:end - 1);
  end
end
%=============================================================================
function lines = column(title, values)
  % the title, a line of dashes and the values, all centered
  width = max(length(title), length(values{1}));
  lines = [{title; repmat('-', 1, length(title))}; values];
  for k = 1:numel(lines)
    missing = width - length(lines{k});
    left = ceil(missing / 2);
    lines{k} = [repmat(' ', 1, left), lines{k}, repmat(' ', 1, missing - left)];
  end
end
%=============================================================================
function lines = columnText(values)
  if isreal(values)
    lines = alignedText(values);
    return
  end
  sign = repmat({' + '}, numel(values), 1);
  sign(imag(values) < 0) = {' - '};
  lines = strcat(alignedText(real(values)), sign, alignedText(abs(imag(values))), 'i');
end
%=============================================================================
function lines = alignedText(values)
  known = abs(values(isfinite(values) & values ~= 0));
  format = '%.4f';
  if ~isempty(known) && (max(known) >= 1e5 || min(known) < 5e-5)
    format = '%.3e';
  elseif all(known == fix(known))
    format = '%d';
  end
  lines = arrayfun(@(x) sprintf(format, x), values, 'UniformOutput', false);
  width = max(cellfun(@length, lines));
  lines = cellfun(@(x) [repmat(' ', 1, width - length(x)), x], lines, 'UniformOutput', false);
end
%=============================================================================
function displayDelays(sys)
  if ~lti.hasChannelDelay(sys)
    return
  end
  unit = sys.TimeUnitValue;
  if sys.TsValue ~= 0
    unit = _('samples');
  end
  titles = {_('Input delays (%s): %s'), _('Output delays (%s): %s'), _('I/O delays (%s): %s')};
  values = {sys.InputDelay.', sys.OutputDelay.', sys.IODelay};
  for k = 1:3
    if any(values{k}(:) > 0)
      txt = num2str(values{k});
      if size(txt, 1) > 1
        txt = mat2str(values{k});
      end
      disp(['  ', sprintf(titles{k}, unit, txt)]);
    end
  end
  lti.displaySeparator();
end
%=============================================================================
