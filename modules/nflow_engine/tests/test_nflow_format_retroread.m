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
% Retro-read contract (nflow-3 frozen with Nelson 2.0.0): every frozen golden
% .nflow under tests/golden_format keeps loading. Each golden is loaded,
% saved, reloaded and saved again:
%   - the first save preserves the golden content (no field lost; only the
%     default start time is added when the file has none),
%   - load -> save is idempotent (second save identical to the first).
% The goldens are frozen (test_nflow_frozen_goldens): never regenerate them.
% Only nflow-3 is read: the development formats and the formats of a later
% version are refused with Nelson:nflow_engine:unsupportedFormatVersion.
%=============================================================================
golden_dir = [modulepath('nflow_engine', 'tests'), filesep, 'golden_format'];
files = dir([golden_dir, filesep, '*.nflow']);
assert_isequal(numel(files), 10);
bdclose('all');
for i = 1:numel(files)
  src = [golden_dir, filesep, files(i).name];
  golden = jsondecode(fileread(src));
  assert_isequal(golden.format, 'nflow-3');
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
  % Nothing from the frozen golden is lost or altered by load -> save.
  assert_isequal(a.startTime, retroread_start_time(golden));
  if ~isfield(golden, 'startTime')
    a = rmfield(a, 'startTime');
  end
  assert_istrue(isequal(golden, a));
  rmfile(f1);
  rmfile(f2);
end
%=============================================================================
% A file written by a newer format generation is rejected with a clear error.
[id, msg] = retroread_load_error('{"format":"nflow-99","name":"future","blocks":[],"connections":[]}');
assert_isequal(id, 'Nelson:nflow_engine:unsupportedFormatVersion:newer');
assert_istrue(contains(msg, 'nflow-99'));
assert_istrue(contains(msg, 'newer version'));
%=============================================================================
% The development formats are no longer read.
for fmt = {'nflow-1', 'nflow-2', 'nblock-1'}
  [id, msg] = retroread_load_error(['{"format":"', fmt{1}, '","name":"legacy","blocks":[],"connections":[]}']);
  assert_isequal(id, 'Nelson:nflow_engine:unsupportedFormatVersion');
  assert_isequal(msg, ['Format ''', fmt{1}, ''' is no longer read: NFlow reads nflow-3 files.']);
end
% A reusable block file is not a model.
[id, msg] = retroread_load_error('{"format":"nblock-2","name":"blk","blocks":[],"connections":[]}');
assert_isequal(id, 'Nelson:nflow_engine:unsupportedFormatVersion:reusableBlock');
assert_istrue(contains(msg, 'reusable block'));
%=============================================================================
% A document without "format" field is an nflow-3 document, and a saved
% document carries the format identifier.
f = [tempname(), '.nflow'];
fid = fopen(f, 'wt');
fwrite(fid, '{"name":"noformat","blocks":[],"connections":[],"sampleTime":0.1,"runtime":1}');
fclose(fid);
load_system(f);
g = [tempname(), '.nflow'];
save_system('noformat', g);
bdclose('all');
d = jsondecode(fileread(g));
assert_isequal(d.format, 'nflow-3');
rmfile(f);
rmfile(g);
new_system('nf_retro_fmt');
f = [tempname(), '.nflow'];
save_system('nf_retro_fmt', f);
bdclose('all');
d = jsondecode(fileread(f));
assert_isequal(d.format, 'nflow-3');
rmfile(f);
%=============================================================================
function t = retroread_start_time(golden)
  t = 0;
  if isfield(golden, 'startTime')
    t = golden.startTime;
  end
end
%=============================================================================
function [id, msg] = retroread_load_error(text)
  f = [tempname(), '.nflow'];
  fid = fopen(f, 'wt');
  fwrite(fid, text);
  fclose(fid);
  id = '';
  msg = '';
  try
    load_system(f);
  catch e
    id = e.identifier;
    msg = e.message;
  end
  rmfile(f);
end
%=============================================================================
