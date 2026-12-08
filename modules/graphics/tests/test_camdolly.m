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
close all;
f = figure('Visible', 'off');
surf(peaks(20));
ax = gca();
camtarget(ax, [0 0 0]);
campos(ax, [0 0 30]);
camup(ax, [0 1 0]);
camdolly(ax, 0.2, 0.1, 0);
asserts.isapprox(campos(ax), [4 2 30], 1e-9);
asserts.isapprox(camtarget(ax), [4 2 0], 1e-9);
asserts.isapprox(camup(ax), [0 1 0], 1e-12);
asserts.isequal(ax.CameraUpVectorMode, 'manual');
%=============================================================================
campos(ax, [0 0 30]);
camtarget(ax, [0 0 0]);
camdolly(ax, 1, 2, 3, 'movetarget', 'data');
asserts.isapprox(campos(ax), [1 2 33], 1e-9);
asserts.isapprox(camtarget(ax), [1 2 3], 1e-9);
%=============================================================================
campos(ax, [0 0 30]);
camtarget(ax, [0 0 0]);
camdolly(ax, 0.1, 0.2, 0.5, 'fixtarget');
asserts.isapprox(campos(ax), [2 4 15], 1e-9);
asserts.isapprox(camtarget(ax), [0 0 0], 1e-12);
%=============================================================================
campos(ax, [0 0 30]);
camtarget(ax, [0 0 0]);
camdolly(ax, 0, 0, 0.5);
asserts.isapprox(campos(ax), [0 0 15], 1e-9);
asserts.isapprox(camtarget(ax), [0 0 -15], 1e-9);
%=============================================================================
asserts.checkerror('camdolly(gca(), ''a'', 0, 0)', getString(message('Nelson:graphics:invalidCamOffset')));
asserts.checkerror('camdolly(gca(), 1, 0, 0, ''bad'')', getString(message('Nelson:camdolly:invalidTargetMode')));
msg = getString(message('Nelson:camdolly:invalidCoordSys'));
asserts.checkerror('camdolly(gca(), 1, 0, 0, ''fixtarget'', ''bad'')', msg);
close all;
