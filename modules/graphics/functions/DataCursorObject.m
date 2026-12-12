%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
classdef DataCursorObject < handle
  % Data cursor mode object returned by datacursormode(fig): one per figure. It
  % reads the data tips of its figure and creates or removes them.
  properties
    Figure = []
    SnapToDataVertex = 'on'
    DisplayStyle = 'datatip'
    UpdateFcn = []
    Interpreter = 'tex'
    DefaultExportVarName = 'cursor_info'
  end
  properties (Dependent)
    % follows the mode of the figure, shared with its toolbar
    Enable
  end
  methods (Static)
    function obj = forFigure(fig)
      % the manager of a figure, created the first time it is asked for
      obj = nelson.graphics.internal.figureModeObject(fig, 'DataCursorObject', @DataCursorObject);
    end
  end
  methods
    function obj = DataCursorObject(fig)
      if nargin > 0
        obj.Figure = fig;
      end
    end
    %=========================================================================
    function value = get.Enable(obj)
      value = interactionModeEnable(obj.Figure, 'datacursor');
    end
    %=========================================================================
    function set.SnapToDataVertex(obj, value)
      obj.SnapToDataVertex = char(interactionOptionsOnOff(value, 'SnapToDataVertex'));
      dataCursorModeOption(obj.Figure, 'DataTipSnap', obj.SnapToDataVertex);
    end
    %=========================================================================
    function set.DisplayStyle(obj, value)
      if ~((ischar(value) && isrow(value)) || isStringScalar(value)) || ...
          ~any(strcmpi(char(value), {'datatip', 'window'}))
        error('Nelson:datacursormode:invalidDisplayStyle', ...
          'DisplayStyle must be ''datatip'' or ''window''.');
      end
      obj.DisplayStyle = lower(char(value));
      dataCursorModeOption(obj.Figure, 'DataTipStyle', obj.DisplayStyle);
    end
    %=========================================================================
    function set.UpdateFcn(obj, value)
      % the text of every tip of the figure follows the new function
      obj.UpdateFcn = value;
      if ~isempty(obj.Figure) && isgraphics(obj.Figure, 'figure')
        nelson.graphics.internal.applyDataTipUpdateFcn(obj.Figure);
      end
    end
    %=========================================================================
    function set.Enable(obj, value)
      nelson.graphics.internal.interactionMode(obj.Figure, 'datacursor', char(interactionOptionsOnOff(value, ...
        'Enable')));
    end
    %=========================================================================
    function info = getCursorInfo(obj)
      % info = getCursorInfo(dcm): Target, Position and DataIndex of every data
      % tip of the figure, the newest first
      tips = flip(figureDataTips(obj));
      n = numel(tips);
      targets = cell(1, n);
      positions = cell(1, n);
      indices = cell(1, n);
      for k = 1:n
        targets{k} = get(tips(k), 'Parent');
        positions{k} = tipPosition(tips(k), targets{k});
        indices{k} = get(tips(k), 'DataIndex');
      end
      info = struct('Target', targets, 'Position', positions, 'DataIndex', indices);
      if n == 0
        info = struct('Target', {}, 'Position', {}, 'DataIndex', {});
      end
    end
    %=========================================================================
    function removeAllDataCursors(obj)
      % removeAllDataCursors(dcm) deletes every data tip of the figure
      delete(figureDataTips(obj));
    end
    %=========================================================================
    function removeDataCursor(obj, tip)
      % removeDataCursor(dcm, tip) deletes one data tip of the figure
      narginchk(2, 2);
      if ~all(isgraphics(tip, 'datatip'))
        error('Nelson:datacursormode:invalidDataTip', _('A data tip is expected.'));
      end
      for k = 1:numel(tip)
        if ~isequal(ancestor(tip(k), 'figure'), obj.Figure)
          error('Nelson:datacursormode:invalidDataTip', _('The data tip belongs to another figure.'));
        end
      end
      delete(tip);
    end
    %=========================================================================
    function tip = createDatatip(obj, target)
      % tip = createDatatip(dcm, target) pins a data tip on the first point of a chart
      narginchk(2, 2);
      if ~isscalar(target) || ~isgraphics(target) || ~isequal(ancestor(target, 'figure'), obj.Figure)
        error('Nelson:datacursormode:invalidTarget', _('A chart of the figure is expected.'));
      end
      tip = datatip(target, 'SnapToDataVertex', obj.SnapToDataVertex);
      nelson.graphics.internal.markModeDataTip(tip);
    end
  end
end
%=============================================================================
function tips = figureDataTips(obj)
  tips = [];
  if ~isempty(obj.Figure) && isgraphics(obj.Figure, 'figure')
    tips = findall(obj.Figure, 'Type', 'datatip');
  end
end
%=============================================================================
function position = tipPosition(tip, target)
  % a chart with z values places its tips in three dimensions
  position = [get(tip, 'X'), get(tip, 'Y')];
  if isprop(target, 'ZData') && ~isempty(get(target, 'ZData'))
    position = [get(tip, 'X'), get(tip, 'Y'), get(tip, 'Z')];
  end
end
%=============================================================================
function dataCursorModeOption(fig, name, value)
  % the page and the renderer read the options of the mode on the figure
  if ~isempty(fig) && isgraphics(fig, 'figure')
    nelson.graphics.internal.interactionMode(fig, name, value);
  end
end
%=============================================================================
