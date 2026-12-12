%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--ADV-CLI MODE-->
%=============================================================================
% ax.InteractionOptions is a value read from the axes, changed, and assigned back;
% its Pan/Zoom/Rotate/DatatipsSupported switches turn single gestures off.
%=============================================================================
function test_axes_interaction_options()
  f = figure('Visible', 'off');
  ax = axes(f);
  io = ax.InteractionOptions;
  assert_isequal(class(io), 'CartesianAxesInteractionOptions');
  assert_isequal(io.LimitsDimensions, "xyz");
  assert_isequal(io.OuterXLimits, [0 0]);
  assert_isequal(char(io.PanSupported), 'on');
  assert_isequal(char(io.PanLimitsBounded), 'off');
  assert_isequal(char(io.ZoomLimitsBounded), 'on');
  assert_isequal(io.RotateIndicator, "none");
  assert_isequal(io.DatatipsPlacementMethod, "vertex");
  assert_isequal(properties(io), {'LimitsDimensions'; 'OuterXLimits'; 'OuterYLimits'; ...
    'OuterZLimits'; 'PanSupported'; 'ZoomSupported'; 'RotateSupported'; 'BrushSupported'; ...
    'RestoredXLimits'; 'RestoredYLimits'; 'RestoredZLimits'; 'RestoredView'; ...
    'PanLimitsBounded'; 'ZoomLimitsBounded'; 'RotateIndicator'; 'DatatipsSupported'; ...
    'DatatipsPlacementMethod'});
%=============================================================================
  % a value: changing the copy leaves the axes alone until it is assigned back
  io.PanSupported = 'off';
  assert_isequal(char(ax.InteractionOptions.PanSupported), 'on');
  ax.InteractionOptions = io;
  assert_isequal(char(ax.InteractionOptions.PanSupported), 'off');
  io.ZoomSupported = false;
  assert_isequal(char(io.ZoomSupported), 'off');
  io.LimitsDimensions = 'XY';
  assert_isequal(io.LimitsDimensions, "xy");
%=============================================================================
  assert_checkerror('io.LimitsDimensions = ''q'';', ...
    'LimitsDimensions must be one of: x, y, z, xy, xz, yz, xyz.');
  assert_checkerror('io.RotateIndicator = ''zzz'';', ...
    'RotateIndicator must be one of: none, azimuthelevation.');
  assert_checkerror('io.DatatipsSupported = ''maybe'';', 'DatatipsSupported must be ''on'' or ''off''.');
  assert_checkerror('io.OuterXLimits = [1 2 3];', 'OuterXLimits must be a vector of 2 real numbers.');
  assert_checkerror('io.OuterXLimits = [2 1];', 'OuterXLimits must be increasing.');
  io.OuterXLimits = [0 10];
  assert_isequal(io.OuterXLimits, [0 10]);
  msg = '';
  try
    ax.InteractionOptions = 5;
  catch e
    msg = e.message;
  end
  assert_istrue(endsWith(msg, 'Interaction options object expected.'));
%=============================================================================
  pax = polaraxes(figure('Visible', 'off'));
  assert_isequal(class(pax.InteractionOptions), 'PolarAxesInteractionOptions');
  assert_isequal(properties(pax.InteractionOptions), {'DatatipsSupported'; 'DatatipsPlacementMethod'});
%=============================================================================
  % the page learns which gestures are off
  ax2 = axes(f, 'Position', [0.1 0.1 0.8 0.8]);
  plot(ax2, 1:10);
  frame = jsondecode(nelson.graphics.internal.webDisplayList(f));
  entry = axesEntry(frame, ax2);
  assert_isfalse(isfield(entry, 'pan'));
  io = ax2.InteractionOptions;
  io.PanSupported = 'off';
  io.ZoomSupported = 'off';
  io.DatatipsSupported = 'off';
  ax2.InteractionOptions = io;
  frame = jsondecode(nelson.graphics.internal.webDisplayList(f));
  entry = axesEntry(frame, ax2);
  assert_isfalse(entry.pan);
  assert_isfalse(entry.zoom);
  assert_isfalse(entry.datatips);
  assert_isfalse(isfield(entry, 'rotate'));
  close all
end
%=============================================================================
function entry = axesEntry(frame, ax)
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
