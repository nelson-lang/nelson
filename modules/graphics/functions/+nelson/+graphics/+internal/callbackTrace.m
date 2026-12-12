%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function varargout = callbackTrace(command, varargin)
  % Test helper: logs the input callbacks of graphics objects in order.
  % nelson.graphics.internal.callbackTrace('start', handles) replaces the input callbacks of each
  % object (figure window callbacks, ButtonDownFcn, key callbacks, uicontrol Callback,
  % ContextMenuOpeningFcn, ItemHitFcn) by loggers and clears the trace.
  % trace = nelson.graphics.internal.callbackTrace('read') returns the entries: Name (object type
  % and callback), SelectionType, CurrentPoint, CurrentObject and EventData.
  % nelson.graphics.internal.callbackTrace('clear') empties the trace.
  switch command
    case 'start'
      setappdata(groot, 'GraphicsCallbackTrace', {});
      handles = varargin{1};
      for k = 1:numel(handles)
        installLoggers(handles(k));
      end
    case 'read'
      varargout{1} = readTrace();
    case 'clear'
      setappdata(groot, 'GraphicsCallbackTrace', {});
    otherwise
      error('Nelson:graphics:invalidTraceCommand', 'Command must be ''start'', ''read'' or ''clear''.');
  end
end
%=============================================================================
function installLoggers(h)
  names = {'WindowButtonDownFcn', 'WindowButtonUpFcn', 'WindowButtonMotionFcn', ...
    'WindowKeyPressFcn', 'WindowKeyReleaseFcn', 'WindowScrollWheelFcn', 'KeyPressFcn', ...
    'KeyReleaseFcn', 'ButtonDownFcn', 'Callback', 'ContextMenuOpeningFcn', 'ItemHitFcn'};
  for k = 1:numel(names)
    if isprop(h, names{k})
      label = [h.Type, '.', names{k}];
      set(h, names{k}, @(src, evt) logCallback(label, src, evt));
    end
  end
end
%=============================================================================
function logCallback(label, src, evt)
  entry = struct('Name', label, 'SelectionType', '', 'CurrentPoint', [], ...
    'CurrentObject', [], 'EventData', evt);
  f = ancestor(src, 'figure');
  if ~isempty(f)
    entry.SelectionType = f.SelectionType;
    entry.CurrentPoint = f.CurrentPoint;
    entry.CurrentObject = f.CurrentObject;
  end
  trace = readTrace();
  trace{end + 1} = entry;
  setappdata(groot, 'GraphicsCallbackTrace', trace);
end
%=============================================================================
function trace = readTrace()
  trace = {};
  if isappdata(groot, 'GraphicsCallbackTrace')
    trace = getappdata(groot, 'GraphicsCallbackTrace');
  end
end
%=============================================================================
