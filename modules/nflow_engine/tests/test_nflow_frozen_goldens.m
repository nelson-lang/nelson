%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--WEIGHT 2-->
% <--ENGLISH IMPOSED-->
%=============================================================================
% The nflow-3 format is frozen with Nelson 2.0.0. The files of
% tests/golden_format are its frozen golden set: the next format generation
% (nflow-4) tests its nflow-3 -> nflow-4 migration on these exact files, so
% they never change. Each one must:
%   - be one of the frozen files, with its frozen content (SHA-256 of the
%     text with LF line endings, so a checkout with CRLF gives the same);
%   - be an nflow-3 file that NFlow.validate accepts;
%   - simulate without error.
% See tests/golden_format/README.md.
%=============================================================================
frozen = { ...
  'golden_acausal.nflow', '4756c75c02f1622779f80698af0cdbc8fc82c601bf29e39a4b6527e0d2cafe6e'; ...
  'golden_basic_causal.nflow', '214712fcde79d52de28ac154e8879cc9680b282380d45e8ec3dcb2035161b0d1'; ...
  'golden_solver_varstep.nflow', 'bf972c1494bc4c92abf25f4fc61c50bb13dbca08bf5fded976f51ca5f3d89b6a'; ...
  'golden_subsystem.nflow', '9c8cd8eedb40d687928332c2ffdd0d73ec6dc82b9fcddbb0470872147e25d27d'; ...
  'golden_typed_params.nflow', '58a9201c8e4d2e75dcea359ff1c998c5e4587a01bedcdd6fef6e3a07aef4830c'; ...
  'golden_v1_discrete_blocks.nflow', '6400631e0bcfcf8de8ebd15216a39b36631167267e5d0fb3d337cb40f0633b3e'; ...
  'golden_v1_model_reference.nflow', '7004210ed9c2feb4d58ccd2464294c7b1f502507d7fa756dd0e6a8866c92d1a4'; ...
  'golden_v1_referenced_gain.nflow', '3ee6eb0ea6943826d055855a7594d622fa0555c8ed72d4dc3afe2e21209eacf0'; ...
  'golden_v1_solver_config.nflow', '1a7b8387f38913d0e1cf4db98e5f00615ca72cb0c0d779383934c1570f36a3ff'; ...
  'golden_v1_structure.nflow', '98a4affe38f3fe43a77bfa213951f1ee6ca3a8913c2fc0e40ed9eee56a6a697f'};
frozenNote = ['the files of nflow_engine/tests/golden_format are frozen with the nflow-3 format ', ...
  '(Nelson 2.0.0): the nflow-3 -> nflow-4 migration tests read them as they are. ', ...
  'Do not edit, add or remove them; a format change goes to nflow-4 with a migration step.'];
goldenDir = fullfile(modulepath('nflow_engine', 'tests'), 'golden_format');
%=============================================================================
% The set of files is frozen.
files = dir(fullfile(goldenDir, '*.nflow'));
present = sort({files.name});
expected = sort(frozen(:, 1)');
if ~isequal(present, expected)
  error(sprintf('The frozen golden set changed (found: %s): %s', strjoin(present, ', '), frozenNote));
end
%=============================================================================
failures = {};
bdclose('all');
for k = 1:size(frozen, 1)
  name = frozen{k, 1};
  file = fullfile(goldenDir, name);
  text = strrep(fileread(file), char([13, 10]), char(10));
  % The content is frozen.
  digest = sha256(text, '-string');
  if ~strcmp(digest, frozen{k, 2})
    failures{end + 1} = sprintf('%s: content changed (SHA-256 %s)', name, digest); %#ok<AGROW>
    continue
  end
  % An nflow-3 file that the format accepts.
  doc = jsondecode(text);
  if ~isfield(doc, 'format') || ~strcmp(doc.format, 'nflow-3')
    failures{end + 1} = sprintf('%s: not an nflow-3 file', name); %#ok<AGROW>
    continue
  end
  [valid, diagnostics] = NFlow.validate(file);
  if ~valid
    failures{end + 1} = sprintf('%s: NFlow.validate: %s', name, diagnostics(1).message); %#ok<AGROW>
    continue
  end
  % It simulates.
  try
    sim(file, 'EnablePacing', 'off');
  catch e
    failures{end + 1} = sprintf('%s: sim: %s', name, e.message); %#ok<AGROW>
  end
  bdclose('all');
end
bdclose('all');
if ~isempty(failures)
  error(sprintf('%d frozen golden failure(s):\n  %s\n%s', numel(failures), ...
    strjoin(failures, '\n  '), frozenNote));
end
%=============================================================================
