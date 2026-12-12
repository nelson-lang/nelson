%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--ADV-CLI MODE-->
%=============================================================================
% A polar axes turns its built-in interactions off and on like a cartesian one.
f = figure('Visible', 'off');
pax = polaraxes(f);
polarplot(pax, linspace(0, 2*pi, 20), 1:20);
assert_isequal(char(get(pax, 'DefaultInteractivity_Hidden')), 'on');
% a polar axes only shows data tips: the page neither pans, zooms nor rotates it
entry = polarEntry(f, pax);
assert_isfalse(entry.pan);
assert_isfalse(entry.zoom);
assert_isfalse(entry.rotate);
assert_isfalse(isfield(entry, 'datatips'));
disableDefaultInteractivity(pax);
assert_isequal(char(get(pax, 'DefaultInteractivity_Hidden')), 'off');
assert_isfalse(polarEntry(f, pax).interactive);
enableDefaultInteractivity(pax);
assert_isequal(char(get(pax, 'DefaultInteractivity_Hidden')), 'on');
assert_isfalse(isfield(polarEntry(f, pax), 'interactive'));
%=============================================================================
% a ui axes is an axes too; a chart is not
uf = uifigure('Visible', 'off');
ua = uiaxes(uf);
disableDefaultInteractivity(ua);
assert_isequal(char(get(ua, 'DefaultInteractivity_Hidden')), 'off');
h = heatmap(f, magic(3));
msg = getString(message('Nelson:graphics:interaction:InvalidInputAxes'));
assert_checkerror('disableDefaultInteractivity(h)', msg, 'Nelson:graphics:interaction:InvalidInputAxes');
assert_checkerror('enableDefaultInteractivity(f)', msg, 'Nelson:graphics:interaction:InvalidInputAxes');
assert_checkerror('disableDefaultInteractivity(1)', msg, 'Nelson:graphics:interaction:InvalidInputAxes');
delete(uf);
close(f);
%=============================================================================
function entry = polarEntry(f, ax)
  frame = jsondecode(nelson.graphics.internal.webDisplayList(f));
  entry = [];
  axesList = frame.rotatableAxes;
  if ~iscell(axesList)
    axesList = num2cell(axesList);
  end
  for k = 1:numel(axesList)
    if axesList{k}.handle == nelson.graphics.internal.webGraphicsHandle(ax, 'number')
      entry = axesList{k};
    end
  end
end
%=============================================================================
