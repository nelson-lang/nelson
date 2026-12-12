%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
classdef RotateObject < handle
  % Rotate mode object of a figure, returned by rotate3d(fig): Enable and
  % RotateStyle follow the mode of the figure, shared with its toolbar.
  properties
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
    RotateStyle
  end
  properties (Dependent, Hidden)
    % older name of ContextMenu
    UIContextMenu
  end
  methods (Static)
    function obj = forFigure(fig)
      % the mode object of a figure, created the first time it is asked for
      obj = nelson.graphics.internal.figureModeObject(fig, 'RotateObject', @RotateObject);
    end
  end
  methods
    function obj = RotateObject(fig)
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
      value = interactionModeEnable(obj.FigureHandle, 'rotate');
    end
    %=========================================================================
    function set.Enable(obj, value)
      nelson.graphics.internal.interactionMode(obj.FigureHandle, 'rotate', char(interactionOptionsOnOff(value, ...
        'Enable')));
    end
    %=========================================================================
    function set.UseLegacyExplorationModes(obj, value)
      obj.UseLegacyExplorationModes = legacyModesValue(obj.UseLegacyExplorationModes, value);
    end
    %=========================================================================
    function value = get.RotateStyle(obj)
      modes = nelson.graphics.internal.interactionMode(obj.FigureHandle);
      value = modes.RotateStyle;
    end
    %=========================================================================
    function set.RotateStyle(obj, value)
      if ~((ischar(value) && isrow(value)) || isStringScalar(value)) || ...
          ~any(strcmp(char(value), {'orbit', 'box'}))
        error('Nelson:graphics:invalidRotateStyle', 'RotateStyle must be ''orbit'' or ''box''.');
      end
      nelson.graphics.internal.interactionMode(obj.FigureHandle, 'RotateStyle', char(value));
    end
    %=========================================================================
    function setAllowAxesRotate(obj, ax, flag)
      % setAllowAxesRotate(ax, flag) allows (1) or forbids (0) the rotate of the axes ax.
      axesModeOption(obj.FigureHandle, 'RotateAllowed', ax, flag);
    end
    %=========================================================================
    function tf = isAllowAxesRotate(obj, ax)
      % isAllowAxesRotate(ax) is true for each axes of ax that the rotate may change.
      tf = axesModeOption(obj.FigureHandle, 'RotateAllowed', ax);
    end
    %=========================================================================
    function set.ButtonDownFilter(obj, value)
      obj.ButtonDownFilter = value;
      reportModeHooks(obj, 'Rotate');
    end
    %=========================================================================
    function set.ActionPreCallback(obj, value)
      obj.ActionPreCallback = value;
      reportModeHooks(obj, 'Rotate');
    end
    %=========================================================================
    function set.ActionPostCallback(obj, value)
      obj.ActionPostCallback = value;
      reportModeHooks(obj, 'Rotate');
    end
  end
end
%=============================================================================
