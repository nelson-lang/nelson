%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% Import an SSP 2.0 system structure description and simulate it.
%
% ReferenceFmus.ssd places three FMI 3.0 Reference FMUs side by side (Van der
% Pol oscillator, bouncing ball, Dahlquist decay). Their parameters are not in
% the description: the system binds the parameter set file ReferenceFmus.ssv,
% whose names (VanDerPol.mu, BouncingBall.e, Dahlquist.k) address the
% parameters of each component.
%=============================================================================
here = fileparts(mfilename('fullpathext'));
ssdFile = [here, '/ReferenceFmus.ssd'];
%=============================================================================
% Both files conform to SSP 2.0.
assert(NFlow.ssp.validate(ssdFile));
assert(NFlow.ssp.validate([here, '/ReferenceFmus.ssv']));
s = NFlow.ssp.info(ssdFile);
disp(['system     : ', s.name, ' (SSP ', s.version, ')']);
for k = 1:numel(s.components)
  disp(['  ', s.components(k).name, ' <- ', s.components(k).source]);
end
pv = NFlow.ssp.readSsv([here, '/ReferenceFmus.ssv']);
disp('parameters :');
disp(pv);
%=============================================================================
% Import: each component becomes an FMU block that uses the FMU in place, with
% the values of the parameter set; the system outputs are logged.
work = tempname();
mkdir(work);
[nflowFile, report] = NFlow.ssp.import(ssdFile, work);
for k = 1:numel(report)
  disp([report(k).level, ': ', report(k).message]);
end
% Open the imported diagram in the NFlow editor, then simulate it.
open_system(nflowFile);
out = sim(nflowFile);
%=============================================================================
f = figure('Name', 'SSP 2.0 - Reference FMUs');
subplot(3, 1, 1);
plot(out.tout, out.vdp_x0);
title('Van der Pol, \mu = 1.5');
ylabel('x_0');
subplot(3, 1, 2);
plot(out.tout, out.ball_h);
title('Bouncing ball, e = 0.8');
ylabel('h (m)');
subplot(3, 1, 3);
plot(out.tout, out.decay_x);
title('Dahlquist, k = 0.5');
ylabel('x');
xlabel('t (s)');
%=============================================================================
