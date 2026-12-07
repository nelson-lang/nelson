%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% Inspect a System Structure and Parameterization (SSP) archive.
%
% ControlledDrivetrain.ssp is the classic controlled-drivetrain composition
% (a Controller FMU driving a Drivetrain FMU, with a speed feedback loop). Its
% structure is taken from the FMPy project's ControlledDrivetrain example
% (https://github.com/CATIA-Systems/FMPy, BSD-2-Clause). The component binaries
% are stripped here to keep the archive small: only the modelDescription.xml
% (interface + version) of its two FMI 2.0 FMUs is kept, so the archive shows
% the SSP topology but cannot be simulated. See ssp2_reference_fmus.m and
% ssp2_signal_conditioning.m for SSP descriptions that import and simulate.
%=============================================================================
drivetrainSsp = [fileparts(mfilename('fullpathext')), '/ControlledDrivetrain.ssp'];
%=============================================================================
% Read the system structure: components and how their connectors are wired.
info = NFlow.ssp.info(drivetrainSsp);
disp(['system     : ', info.name]);
disp(['components : ', num2str(numel(info.components))]);
for i = 1:numel(info.components)
  c = info.components(i);
  disp(['  ', c.name, ' <- ', c.source]);
end
disp(['connections: ', num2str(numel(info.connections))]);
for i = 1:numel(info.connections)
  cn = info.connections(i);
  % An empty startElement is a system input; an empty endElement a system output.
  from = cn.startElement; if isempty(from); from = '(system)'; end
  to = cn.endElement; if isempty(to); to = '(system)'; end
  disp(['  ', from, '.', cn.startConnector, ' -> ', to, '.', cn.endConnector]);
end
%=============================================================================
% The package is valid SSP: NFlow.ssp.validate checks it against the schemas.
disp(['valid      : ', mat2str(info.valid)]);
%=============================================================================
