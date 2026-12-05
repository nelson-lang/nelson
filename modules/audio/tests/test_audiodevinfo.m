%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--AUDIO OUTPUT REQUIRED-->
% <--AUDIO INPUT REQUIRED-->
%=============================================================================
r = audiodevinfo();
asserts.isequal(class(r), 'struct');
f = fieldnames(r);
asserts.isequal(f, {'input'; 'output'});
%=============================================================================
if (isempty(r.input))
  return
end
if (isempty(r.output))
  return
end
%=============================================================================
info = audiodevinfo();
REF_fieldnames = {'Name';
  'DriverVersion';
  'MaxChannels';
  'DefaultSampleRate';
  'DefaultLowLatency';
  'DefaultHighLatency';
  'ID'};
for in_audio = info.input'
  asserts.isequal(fieldnames(in_audio), REF_fieldnames);
  asserts.istrue(isnumeric(in_audio.ID) && isscalar(in_audio.ID));
  asserts.istrue(ischar(in_audio.Name));
end
for out_audio = info.output'
  asserts.isequal(fieldnames(out_audio), REF_fieldnames);
  asserts.istrue(isnumeric(out_audio.ID) && isscalar(out_audio.ID));
  asserts.istrue(ischar(out_audio.Name));
end
%=============================================================================
if ismac()
  return
end
%=============================================================================
% Ask for a format the first device reports as its own default: a fixed
% 44100 Hz stereo request fails on devices that only run at 48000 Hz or on a
% mono microphone (WDM-KS headsets, for example).
OUTPUT_DEVICE = 0;
outRate = info.output(1).DefaultSampleRate;
outChannels = min(2, info.output(1).MaxChannels);
R1 = audiodevinfo(OUTPUT_DEVICE, outRate, 16, outChannels);
asserts.istrue(R1 ~= -1);
R2 = audiodevinfo(OUTPUT_DEVICE, R1, outRate, 16, outChannels);
asserts.istrue(R2);
%=============================================================================
INPUT_DEVICE = 1;
inRate = info.input(1).DefaultSampleRate;
inChannels = min(2, info.input(1).MaxChannels);
R3 = audiodevinfo(INPUT_DEVICE, inRate, 16, inChannels);
asserts.istrue(R3 ~= -1);
R4 = audiodevinfo(INPUT_DEVICE, R3, inRate, 16, inChannels);
asserts.istrue(R4);
%=============================================================================
% audiodevinfo(IO) is the number of devices, not a device ID: query the first
% output device by its own ID.
asserts.istrue(audiodevinfo(OUTPUT_DEVICE) > 0);
outputID = info.output(1).ID;
support = audiodevinfo(OUTPUT_DEVICE, outputID, outRate, 16, outChannels);
asserts.istrue(support);
%=============================================================================
support = audiodevinfo(OUTPUT_DEVICE, outputID, 961000, 16, 2);
asserts.isfalse(support);
%=============================================================================
