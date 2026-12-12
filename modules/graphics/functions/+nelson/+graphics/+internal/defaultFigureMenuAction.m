%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function defaultFigureMenuAction(source, ~)
  % The items of the default figure menus that the engine runs; the Tag of the item
  % chosen names the action, the window runs the others.
  fig = ancestor(source, 'figure');
  if isempty(fig) || ~isgraphics(fig)
    return
  end
  switch source.Tag
    case 'figMenuNewFigure'
      figure();
    case 'figMenuOpen'
      [file, folder] = uigetfile('*.fig', 'Open');
      if ischar(file)
        openfig(fullfile(folder, file));
      end
    case 'figMenuFileSave'
      saveFigure(fig);
    case {'figMenuEditGCA', 'figMenuEditGCO', 'figMenuPropertyInspector'}
      inspect(inspectedObject(fig, source.Tag));
    case 'figMenuFigureToolbar'
      fig.ToolBar = choice(strcmp(char(fig.ToolBar), 'none'), 'figure', 'none');
      source.Checked = choice(strcmp(char(fig.ToolBar), 'figure'), 'on', 'off');
    case 'figMenuCameraToolbar'
      cameratoolbar(fig, 'toggle');
      source.Checked = choice(cameratoolbar(fig, 'GetVisible'), 'on', 'off');
    case 'figLinked'
      linkdata(fig, 'toggle');
      source.Checked = choice(strcmp(char(linkdata(fig).Enable), 'on'), 'on', 'off');
    case {'figMenuHelpGraphics', 'figMenuHelpAnnotatingGraphs', 'figMenuHelpPrintingExport'}
      doc(helpPage(source.Tag));
  end
end
%=============================================================================
function saveFigure(fig)
  % the file the figure came from, else a file asked for
  filename = char(fig.FileName);
  if isempty(filename)
    [file, folder] = uiputfile('*.fig', 'Save');
    if ~ischar(file)
      return
    end
    filename = fullfile(folder, file);
  end
  savefig(fig, filename);
  fig.FileName = filename;
end
%=============================================================================
function h = inspectedObject(fig, tag)
  switch tag
    case 'figMenuEditGCA'
      h = fig.CurrentAxes;
    case 'figMenuEditGCO'
      h = fig.CurrentObject;
    otherwise
      h = fig;
  end
  if isempty(h)
    h = fig;
  end
end
%=============================================================================
function name = helpPage(tag)
  switch tag
    case 'figMenuHelpAnnotatingGraphs'
      name = 'annotation';
    case 'figMenuHelpPrintingExport'
      name = 'print';
    otherwise
      name = 'figure';
  end
end
%=============================================================================
function value = choice(condition, whenTrue, whenFalse)
  value = whenFalse;
  if condition
    value = whenTrue;
  end
end
%=============================================================================
