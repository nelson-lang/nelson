%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
classdef ZoomObject < handle
  % Zoom mode object of a figure, returned by zoom(fig): Enable, Motion and
  % Direction follow the mode of the figure, shared with its toolbar.
  properties
    RightClickAction = 'PostContextMenu'
    ButtonDownFilter = []
    ActionPreCallback = []
    ActionPostCallback = []
    ContextMenu = []
    UseLegacyExplorationModes = nelson.lang.OnOffSwitchState.off
  end
  properties (SetAccess = private)
    FigureHandle = []
  end
  properties (Dependent)
    Enable
    Motion
    Direction
  end
  properties (Dependent, Hidden)
    % older name of ContextMenu
    UIContextMenu
  end
  methods (Static)
    function obj = forFigure(fig)
      % the mode object of a figure, created the first time it is asked for
      obj = nelson.graphics.internal.figureModeObject(fig, 'ZoomObject', @ZoomObject);
    end
  end
  methods
    function obj = ZoomObject(fig)
      if nargin > 0
        obj.FigureHandle = fig;
      end
    end
    %=========================================================================
    function set.ContextMenu(obj, value)
      obj.ContextMenu = modeContextMenuValue(value);
    end
    %=========================================================================
    function value = get.UIContextMenu(obj)
      value = obj.ContextMenu;
    end
    %=========================================================================
    function set.UIContextMenu(obj, value)
      obj.ContextMenu = value;
    end
    %=========================================================================
    function value = get.Enable(obj)
      value = interactionModeEnable(obj.FigureHandle, 'zoom');
    end
    %=========================================================================
    function set.Enable(obj, value)
      nelson.graphics.internal.interactionMode(obj.FigureHandle, 'zoom', char(interactionOptionsOnOff(value, ...
        'Enable')));
    end
    %=========================================================================
    function set.UseLegacyExplorationModes(obj, value)
      obj.UseLegacyExplorationModes = legacyModesValue(obj.UseLegacyExplorationModes, value);
    end
    %=========================================================================
    function value = get.Motion(obj)
      modes = nelson.graphics.internal.interactionMode(obj.FigureHandle);
      value = modes.ZoomMotion;
    end
    %=========================================================================
    function set.Motion(obj, value)
      if ~((ischar(value) && isrow(value)) || isStringScalar(value)) || ...
          ~any(strcmp(char(value), {'horizontal', 'vertical', 'both'}))
        error('Nelson:graphics:invalidModeMotion', 'Motion must be ''horizontal'', ''vertical'' or ''both''.');
      end
      nelson.graphics.internal.interactionMode(obj.FigureHandle, 'ZoomMotion', char(value));
    end
    %=========================================================================
    function value = get.Direction(obj)
      modes = nelson.graphics.internal.interactionMode(obj.FigureHandle);
      value = modes.ZoomDirection;
    end
    %=========================================================================
    function set.Direction(obj, value)
      if ~((ischar(value) && isrow(value)) || isStringScalar(value)) || ...
          ~any(strcmp(char(value), {'in', 'out'}))
        error('Nelson:graphics:invalidZoomDirection', 'Direction must be ''in'' or ''out''.');
      end
      nelson.graphics.internal.interactionMode(obj.FigureHandle, 'ZoomDirection', char(value));
    end
    %=========================================================================
    function setAxes3DPanAndZoomStyle(obj, ax, style)
      % setAxes3DPanAndZoomStyle(ax, style) stores the 3-D pan and zoom style
      % ('limits' or 'camera') on the given axes.
      narginchk(3, 3);
      if ~isgraphics(ax, 'axes')
        error('Nelson:zoom:invalidAxes', _('An axes handle is expected.'));
      end
      if ~(ischar(style) && isrow(style)) && ~isStringScalar(style)
        error('Nelson:zoom:invalidStyle', _('Style must be ''limits'' or ''camera''.'));
      end
      style = lower(convertStringsToChars(style));
      if ~any(strcmp(style, {'limits', 'camera'}))
        error('Nelson:zoom:invalidStyle', _('Style must be ''limits'' or ''camera''.'));
      end
      setappdata(ax, 'Axes3DPanAndZoomStyle', style);
    end
    %=========================================================================
    function setAllowAxesZoom(obj, ax, flag)
      % setAllowAxesZoom(ax, flag) allows (1) or forbids (0) the zoom of the axes ax.
      axesModeOption(obj.FigureHandle, 'ZoomAllowed', ax, flag);
    end
    %=========================================================================
    function tf = isAllowAxesZoom(obj, ax)
      % isAllowAxesZoom(ax) is true for each axes of ax that the zoom may change.
      tf = axesModeOption(obj.FigureHandle, 'ZoomAllowed', ax);
    end
    %=========================================================================
    function setAxesZoomMotion(obj, ax, motion)
      % setAxesZoomMotion(ax, motion) gives the axes ax their own zoom motion:
      % 'horizontal', 'vertical' or 'both'.
      axesModeOption(obj.FigureHandle, 'ZoomMotion', ax, motion);
    end
    %=========================================================================
    function motion = getAxesZoomMotion(obj, ax)
      % getAxesZoomMotion(ax) is the zoom motion of each axes of ax, in a cell column.
      motion = axesModeOption(obj.FigureHandle, 'ZoomMotion', ax);
    end
    %=========================================================================
    function setAxesZoomConstraint(obj, ax, constraint)
      % setAxesZoomConstraint(ax, constraint) is setAxesZoomMotion with 'x',
      % 'y' or 'unconstrained'.
      axesModeOption(obj.FigureHandle, 'ZoomConstraint', ax, constraint);
    end
    %=========================================================================
    function constraint = getAxesZoomConstraint(obj, ax)
      % getAxesZoomConstraint(ax) is the constraint of each axes of ax, in a cell column.
      constraint = axesModeOption(obj.FigureHandle, 'ZoomConstraint', ax);
    end
    %=========================================================================
    function style = getAxes3DPanAndZoomStyle(obj, ax)
      % getAxes3DPanAndZoomStyle(ax) is the 3-D pan and zoom style of each axes
      % of ax ('limits' or 'camera'), in a cell column.
      style = axes3DPanAndZoomStyle(ax);
    end
    %=========================================================================
    function set.ButtonDownFilter(obj, value)
      obj.ButtonDownFilter = value;
      reportModeHooks(obj, 'Zoom');
    end
    %=========================================================================
    function set.ActionPreCallback(obj, value)
      obj.ActionPreCallback = value;
      reportModeHooks(obj, 'Zoom');
    end
    %=========================================================================
    function set.ActionPostCallback(obj, value)
      obj.ActionPostCallback = value;
      reportModeHooks(obj, 'Zoom');
    end
  end
end
%=============================================================================
