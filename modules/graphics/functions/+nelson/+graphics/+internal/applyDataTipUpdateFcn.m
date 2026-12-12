%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function applyDataTipUpdateFcn(f, tips)
  % The text of the data tips of the figure f (or of the tips given) from the
  % UpdateFcn of its data cursor mode: called with the tip and an event whose
  % Target, Position and DataIndex say where it sits. Without one, the tips read
  % their own rows.
  if isempty(f) || ~isappdata(f, 'DataCursorObject')
    return;
  end
  manager = getappdata(f, 'DataCursorObject');
  if isempty(manager) || ~isvalid(manager)
    return;
  end
  if nargin < 2
    tips = findall(f, 'Type', 'datatip');
  end
  fcn = manager.UpdateFcn;
  for k = 1:numel(tips)
    text = {};
    if ~isempty(fcn)
      text = updateText(fcn, tips(k));
    end
    set(tips(k), 'UpdateFcnText_Hidden', text);
  end
end
%=============================================================================
function text = updateText(fcn, tip)
  target = get(tip, 'Parent');
  position = [get(tip, 'X'), get(tip, 'Y')];
  if isprop(target, 'ZData') && ~isempty(get(target, 'ZData'))
    position(3) = get(tip, 'Z');
  end
  event = struct('Target', target, 'Position', position, 'DataIndex', get(tip, 'DataIndex'));
  args = {};
  if iscell(fcn)
    args = fcn(2:end);
    fcn = fcn{1};
  end
  try
    text = textLines(feval(fcn, tip, event, args{:}));
  catch failure
    warning('Nelson:datacursormode:updateFcnFailed', ...
      'The UpdateFcn of the data cursor mode failed: %s', failure.message);
    text = {};
  end
end
%=============================================================================
function lines = textLines(value)
  % a character vector (its newlines too), the rows of a character matrix, a
  % string array or a cell array of them, one line each
  if isstring(value)
    value = cellstr(value);
  elseif ischar(value)
    value = cellstr(value);
  end
  lines = {};
  if ~iscell(value)
    return;
  end
  parts = cell(1, numel(value));
  for k = 1:numel(value)
    item = value{k};
    if isstring(item)
      item = char(item);
    end
    if ischar(item)
      parts{k} = strsplit(item, newline);
    else
      parts{k} = {num2str(item)};
    end
  end
  lines = reshape([parts{:}], [], 1);
end
%=============================================================================
