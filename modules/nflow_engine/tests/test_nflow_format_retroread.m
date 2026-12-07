%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--ENGLISH IMPOSED-->
%=============================================================================
% Retro-read contract (format freeze, 1.0.0-beta.1): every frozen golden
% .nflow committed under tests/golden_format must keep loading in all later
% versions. Each golden is loaded, saved, reloaded and saved again:
%   - the first save must preserve the golden content (no field lost),
%   - load -> save must be idempotent (second save identical to the first).
% The goldens are frozen files: never regenerate them; when the format
% evolves, new readers must keep reading these exact bytes (migrating if
% needed).
%=============================================================================
golden_dir = [modulepath('nflow_engine', 'tests'), filesep, 'golden_format'];
files = dir([golden_dir, filesep, '*.nflow']);
assert_isequal(numel(files), 5);
bdclose('all');
for i = 1:numel(files)
  src = [golden_dir, filesep, files(i).name];
  golden = jsondecode(fileread(src));
  h = load_system(src);
  name = get_param(h, 'Name');
  f1 = [tempname(), '.nflow'];
  save_system(name, f1);
  bdclose(name);
  h2 = load_system(f1);
  f2 = [tempname(), '.nflow'];
  save_system(get_param(h2, 'Name'), f2);
  bdclose('all');
  a = jsondecode(fileread(f1));
  b = jsondecode(fileread(f2));
  % Idempotent round-trip: save -> load -> save is stable.
  assert_istrue(isequal(a, b));
  % The goldens are nflow-2 files: a save migrates them to nflow-3, which
  % changes the format identifier, adds the default start time and gives the
  % sine Frequency in rad/s instead of Hz.
  assert_isequal(a.format, 'nflow-3');
  assert_isequal(a.startTime, 0);
  a.blocks = retroread_sine_to_hz(a.blocks, golden.blocks);
  % Nothing else from the frozen golden is lost or altered by load -> save.
  a.format = golden.format;
  if ~isfield(golden, 'startTime')
    a = rmfield(a, 'startTime');
  end
  assert_istrue(isequal(golden, a));
  rmfile(f1);
  rmfile(f2);
end
%=============================================================================
% A file written by a newer format generation is rejected with a clear error.
f = [tempname(), '.nflow'];
fid = fopen(f, 'wt');
fwrite(fid, '{"format":"nflow-99","name":"future","blocks":[],"connections":[]}');
fclose(fid);
msg = '';
try
  load_system(f);
catch e
  msg = e.message;
end
assert_istrue(~isempty(strfind(msg, 'nflow-99')));
assert_istrue(~isempty(strfind(msg, 'newer version')));
rmfile(f);
%=============================================================================
% The pre-2 legacy layout stays rejected.
f = [tempname(), '.nflow'];
fid = fopen(f, 'wt');
fwrite(fid, '{"format":"nflow-1","name":"legacy","blocks":[],"connections":[]}');
fclose(fid);
msg = '';
try
  load_system(f);
catch e
  msg = e.message;
end
assert_istrue(~isempty(strfind(msg, 'legacy format ''nflow-1''')));
rmfile(f);
%=============================================================================
% A missing "format" field keeps loading (files predating the identifier),
% and a saved document carries the current format identifier.
f = [tempname(), '.nflow'];
fid = fopen(f, 'wt');
fwrite(fid, '{"name":"noformat","blocks":[],"connections":[],"sampleTime":0.1,"runtime":1}');
fclose(fid);
load_system(f);
bdclose('all');
rmfile(f);
new_system('nf_retro_fmt');
f = [tempname(), '.nflow'];
save_system('nf_retro_fmt', f);
bdclose('all');
d = jsondecode(fileread(f));
assert_isequal(d.format, 'nflow-3');
rmfile(f);
%=============================================================================
function saved = retroread_sine_to_hz(saved, frozen)
  % Checks that each sine Frequency of the saved model is the frozen nflow-2
  % value (Hz) times 2*pi, then puts the frozen value back for the comparison.
  for k = 1:numel(saved)
    if iscell(saved)
      b = saved{k};
      g = frozen{k};
    else
      b = saved(k);
      g = frozen(k);
    end
    if strcmp(b.type, 'sine')
      assert_isapprox(b.params.Frequency, 2 * pi * g.params.Frequency, 1e-12);
      b.params.Frequency = g.params.Frequency;
    end
    if isfield(b, 'params') && isstruct(b.params) && isfield(b.params, 'subsystem')
      b.params.subsystem.blocks = retroread_sine_to_hz(b.params.subsystem.blocks, ...
        g.params.subsystem.blocks);
    end
    if iscell(saved)
      saved{k} = b;
    else
      saved(k) = b;
    end
  end
end
%=============================================================================
