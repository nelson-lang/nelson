%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% Import an SSP 2.0 description whose connections convert their signals.
%
% In SignalConditioning.ssd the height of a bouncing ball (FMI 3.0 Reference
% FMU, in m) feeds a Feedthrough FMU twice:
%   - to an input declared in mm: the units of the two connectors imply a
%     conversion, imported as a Unit Conversion block;
%   - through a linear transformation y = -h + 1 (the depth below the start
%     height), imported as Gain and Bias blocks.
% The Feedthrough component declares only the inputs and outputs it uses: its
% other inputs get no port and keep their start values.
%=============================================================================
here = fileparts(mfilename('fullpathext'));
ssdFile = [here, '/SignalConditioning.ssd'];
assert(NFlow.ssp.validate(ssdFile));
%=============================================================================
work = tempname();
mkdir(work);
[nflowFile, report] = NFlow.ssp.import(ssdFile, work);
for k = 1:numel(report)
  disp([report(k).level, ' ', report(k).code, ': ', report(k).message]);
end
% The blocks the connections became.
m = jsondecode(fileread(nflowFile));
blocks = m.blocks;
if ~iscell(blocks)
  blocks = num2cell(blocks);
end
for k = 1:numel(blocks)
  disp(['  ', blocks{k}.id, ' (', blocks{k}.type, ')']);
end
%=============================================================================
% Open the imported diagram in the NFlow editor, then simulate it.
open_system(nflowFile);
out = sim(nflowFile);
f = figure('Name', 'SSP 2.0 - signal conditioning');
subplot(2, 1, 1);
plot(out.tout, out.height_mm);
title('Height, converted from m to mm');
ylabel('mm');
subplot(2, 1, 2);
plot(out.tout, out.depth);
title('Depth below the start height: -h + 1');
ylabel('m');
xlabel('t (s)');
%=============================================================================
