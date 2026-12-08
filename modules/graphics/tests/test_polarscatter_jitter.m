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
% On a polar axes the X and Y jitter are the theta and R jitter.
pa = polaraxes(figure('Visible', 'off'));
h = polarscatter(pa, 0:0.1:1, 1:11);
asserts.isequal(char(h.ThetaJitter), 'none');
h.XJitter = 'rand';
asserts.isequal(char(h.ThetaJitter), 'rand');
asserts.isequal(char(h.RJitter), 'none');
h.RJitter = 'randn';
asserts.isequal(char(h.YJitter), 'randn');
h.ThetaJitter = 'none';
asserts.isequal(char(h.XJitter), 'none');
asserts.isequal(h.ThetaJitterWidth, 0.9);
%=============================================================================
% the markers move within the jitter width, and stay put on another change
h = polarscatter(pa, zeros(1, 20), ones(1, 20));
h.ThetaJitter = 'rand';
state = h.UserData;
theta = state.Renderer(1).ThetaData;
asserts.isequal(numel(theta), 20);
asserts.istrue(all(abs(theta) <= 0.45 + eps));
asserts.istrue(any(theta ~= 0));
h.Marker = '+';
state = h.UserData;
asserts.isequal(state.Renderer(1).ThetaData, theta);
asserts.isequal(char(state.Renderer(1).Marker), '+');
%=============================================================================
% marker colours follow the scatter
h.MarkerFaceColor = 'flat';
state = h.UserData;
asserts.isequal(state.Renderer(1).MarkerFaceColor, state.Renderer(1).Color);
h.MarkerEdgeColor = 'none';
state = h.UserData;
asserts.isequal(char(state.Renderer(1).MarkerEdgeColor), 'none');
h.SizeData = 81;
state = h.UserData;
asserts.isequal(state.Renderer(1).MarkerSize, 9);
%=============================================================================
