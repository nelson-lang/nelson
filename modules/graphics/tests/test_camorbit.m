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
% the expected values are those of the default figure of a 1536x864 screen
set(groot, 'DefaultFigurePosition', [338 144 859 517]);
close all;
f = figure('Visible', 'off');
surf(peaks(20));
ax = gca();
camtarget(ax, [0 0 0]);
campos(ax, [0 -30 0]);
camup(ax, [0 0 1]);
% the orbit turns in the space scaled by the data aspect ratio
camorbit(ax, 90, 0);
asserts.isapprox(ax.DataAspectRatio, [1.25 1.25 1], 1e-12);
asserts.isapprox(campos(ax), [30 0 0], 1e-9);
asserts.isapprox(camup(ax), [0 0 1], 1e-12);
camorbit(ax, 0, 30);
asserts.isapprox(campos(ax), [25.9807621135332 0 12], 1e-9);
asserts.isapprox(camup(ax), [-0.625 0 0.866025403784439], 1e-9);
camorbit(ax, 20, 10, 'camera');
asserts.isapprox(campos(ax), [21.4383053142827 10.104722665004 14.7142085371103], 1e-9);
asserts.isapprox(camup(ax), [-0.792147951077495 -0.0742389682673558 0.771280576369176], 1e-9);
% the limits the reference gives this rolled camera (see the journal: rolled cameras)
ax.ZLim = [-6.360502380140244 10];
camorbit(ax, 15, 5, 'data', 'x');
asserts.isapprox(campos(ax), [19.7306425822595 4.43103762146207 17.853261989675], 1e-9);
asserts.isapprox(camup(ax), [-0.840411361971903 -0.325622350155413 0.675590871263201], 1e-9);
asserts.isequal(ax.CameraPositionMode, 'manual');
asserts.isequal(ax.CameraUpVectorMode, 'manual');
asserts.isequal(ax.CameraTargetMode, 'manual');
asserts.checkerror('camorbit(gca(), ''a'', ''b'')', getString(message('Nelson:graphics:invalidCamAngle')));
asserts.checkerror('camorbit(gca(), 1, 2, ''bad'')', getString(message('Nelson:camorbit:invalidCoordSys')));
%=============================================================================
% a camera turned about its line of sight measures the rulers as it shows them
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
ax = axes(f);
surf(ax, peaks(20));
drawnow();
camorbit(ax, 15, 5, 'data', 'x');
drawnow();
asserts.isapprox(ax.View, [-32.7188 22.6953], 1e-4);
asserts.isequal([ax.XLim, ax.YLim], [0 20 0 20]);
asserts.isequal(ax.XTick, 0:5:20);
asserts.isequal(ax.YTick, [0 10 20]);
asserts.isequal(ax.ZTick, -5:5:10);
close(f);
%=============================================================================
close all;
