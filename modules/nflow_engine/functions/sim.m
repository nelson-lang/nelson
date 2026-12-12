%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function varargout = sim(model, varargin)
  % sim  Run an nflow simulation of a model.
  %
  %   out = sim(model)
  %   out = sim(model, 'StopTime', T)
  %   out = sim(model, 'StopTime', T, 'SampleTime', dt)
  %   out = sim(model, 'StartTime', T0, 'StopTime', T)
  %   out = sim(model, 'Solver', name, 'RelTol', tol, ...)
  %
  %   model is a loaded system (name or handle) or the path to a .nflow file.
  %   'StartTime', 'StopTime' and 'SampleTime' (or 'FixedStep') override the
  %   values stored in the model. The run covers [StartTime, StopTime].
  %   'Solver', 'RelTol', 'AbsTol', 'MaxStep', 'MinStep', 'InitialStep' and
  %   'ZeroCrossControl' override the solver configuration, as do 'MaxOrder',
  %   'SolverJacobianMethodControl', 'MaxConsecutiveZCs',
  %   'ConsecutiveZCsStepRelTol', 'MaxConsecutiveZCsMsg',
  %   'MaxConsecutiveMinStep', 'EnableFixedStepZeroCrossing', 'OutputOption',
  %   'OutputTimes' and 'Refine' (checked by the engine). A de facto standard
  %   solver name the engine substitutes (for example 'ode15s', run by the BDF
  %   method of CVODES) raises a 'Nelson:nflow_engine:solverSubstituted'
  %   warning.
  %
  %   out is a structure holding the simulation results: one field per
  %   To Workspace block (its VariableName), plus 'tout' (the time vector).
  %   From Workspace blocks read their signal from the base workspace, and
  %   To Workspace blocks also write their result there, as during an
  %   interactive run.
  %
  %   If the model carries a top-level 'stopFcn' field (a text blob of Nelson
  %   commands), it runs in the base workspace once
  %   the run stops, with the result exposed as 'out'. It fires only from
  %   sim() (never on model load) and runs even when no output is requested,
  %   e.g. set stopFcn to 'NFlow.plotScopes(out)' to pop the scopes up.
  narginchk(1, inf);
  nargoutchk(0, 1);

  options = sim_parse_options(varargin);
  [documentJson, baseDir] = sim_model_json(model);
  documentJson = prepare_model_json(documentJson);
  % Decoded only to read scalar defaults and to map To Workspace outputs; the
  % blocks/connections are NOT re-encoded from here. jsondecode homogenizes a
  % heterogeneous / nested-subsystem block array and collapses a subsystem's
  % inner diagram, so the model's raw JSON is passed straight to the engine and
  % only scalar run overrides (sample time, duration, solver, tolerances,
  % variables) are sent alongside as a small object the engine overlays.
  document = jsondecode(documentJson);

  overrides = struct();
  sampleTime = sim_time_field(document, 'sampleTime', 0.01);
  duration = sim_time_field(document, 'runtime', 10);
  if isfield(options, 'StopTime')
    duration = options.StopTime;
  end
  if isfield(options, 'SampleTime')
    sampleTime = options.SampleTime;
  end
  if isfield(options, 'FixedStep')
    sampleTime = options.FixedStep; % the base step of a fixed-step run
  end
  startTime = sim_time_field(document, 'startTime', 0);
  if isfield(options, 'StartTime')
    startTime = options.StartTime;
  end
  overrides.sampleTime = sampleTime;
  overrides.startTime = startTime;
  overrides.duration = duration;
  overrides.variables = sim_variables(document);
  if isfield(options, 'EnablePacing')
    overrides.realTime = options.EnablePacing;
  end
  % Relative asset paths (FMU packages) resolve against the model's folder.
  if ~isempty(baseDir) && ~(isfield(document, 'baseDir') && ~isempty(document.baseDir))
    overrides.baseDir = baseDir;
  end

  % The model's solver configuration travels with its JSON; a call option
  % overrides it. The engine owns the solver-name table: it normalizes the name
  % (a de facto standard name runs its NFlow solver), rejects an unknown one and
  % reports a substituted method in the result's 'warnings'.
  if isfield(options, 'Solver')
    overrides.solver = options.Solver;
  end
  overrides = sim_forward_tol(overrides, document, options, 'relTol', 'RelTol');
  overrides = sim_forward_tol(overrides, document, options, 'absTol', 'AbsTol');
  overrides = sim_forward_tol(overrides, document, options, 'maxStep', 'MaxStep');
  if isfield(options, 'MinStep')
    overrides.minStep = options.MinStep;
  end
  if isfield(options, 'InitialStep')
    overrides.initialStep = options.InitialStep;
  end
  if isfield(options, 'ZeroCrossControl')
    overrides.zeroCrossControl = options.ZeroCrossControl;
  end
  configKeys = sim_solver_config_keys();
  for k = 1:size(configKeys, 1)
    if isfield(options, configKeys{k, 1})
      overrides.(configKeys{k, 2}) = options.(configKeys{k, 1});
    end
  end

  resultJson = nelson.nflow.internal.simulate(documentJson, jsonencode(overrides));
  result = jsondecode(resultJson);
  if ~isfield(result, 'status') || ~strcmp(result.status, 'done')
    reason = 'unknown error';
    if isfield(result, 'reason')
      reason = result.reason;
    end
    error('Nelson:nflow_engine:simFailed', 'Simulation of ''%s'' failed: %s', ...
      sim_model_label(model, document), reason);
  end
  sim_report_warnings(result, sim_model_label(model, document));

  % A StopFcn callback (a text blob of Nelson commands stored in the model,
  % executed in the base workspace) runs once the results are ready, even when
  % the caller asked for no output, so the output must be built whenever a
  % callback is present.
  stopFcn = sim_field(document, 'stopFcn', '');
  hasStopFcn = (ischar(stopFcn) || (isstring(stopFcn) && isscalar(stopFcn))) ...
    && ~isempty(strtrim(char(stopFcn)));
  out = [];
  if nargout >= 1 || hasStopFcn
    out = NFlow.internal.buildSimOutput(result, document);
  end
  if nargout >= 1
    varargout{1} = out;
  end
  if hasStopFcn
    NFlow.internal.runStopFcn(char(stopFcn), out);
  end
end
%=============================================================================
function options = sim_parse_options(args)
  options = struct();
  configNames = sim_solver_config_keys();
  configNames = configNames(:, 1)';
  if mod(numel(args), 2) ~= 0
    error('Nelson:nflow_engine:simArgs:simExpectsNameValuePairsAfter', 'sim expects name/value pairs after the model.');
  end
  for k = 1:2:numel(args)
    name = args{k};
    if ~(ischar(name) || (isstring(name) && isscalar(name)))
      error('Nelson:nflow_engine:simArgs:parameterNamesStrings', 'Parameter names must be strings.');
    end
    name = char(name);
    value = args{k + 1};
    switch name
      case {'StartTime', 'StopTime', 'SampleTime', 'FixedStep', 'RelTol', 'AbsTol', ...
          'MaxStep', 'MinStep', 'InitialStep'}
        if (ischar(value) || isstring(value))
          value = str2double(char(value));
        end
        if ~(isnumeric(value) && isscalar(value) && isfinite(value))
          error('Nelson:nflow_engine:simArgs', '%s must be a finite numeric scalar.', name);
        end
        options.(name) = double(value);
      case 'EnablePacing'
        % 'on' paces the run on the wall clock, 'off' runs as fast as
        % possible. Absent, a model with dashboard blocks is paced.
        if islogical(value) && isscalar(value)
          options.EnablePacing = value;
        elseif (ischar(value) || (isstring(value) && isscalar(value))) ...
            && any(strcmp(char(value), {'on', 'off'}))
          options.EnablePacing = strcmp(char(value), 'on');
        else
          error('Nelson:nflow_engine:simArgs:enablePacing', '''EnablePacing'' must be ''on'' or ''off''.');
        end
      case 'Solver'
        if ~(ischar(value) || (isstring(value) && isscalar(value)))
          error('Nelson:nflow_engine:simArgs:solverAString', '''Solver'' must be a string.');
        end
        options.Solver = char(value);
      case 'ZeroCrossControl'
        if ~((ischar(value) || (isstring(value) && isscalar(value))) ...
            && any(strcmp(char(value), {'UseLocalSettings', 'EnableAll', 'DisableAll'})))
          error('Nelson:nflow_engine:simArgs:zeroCrossControl', ...
            '''ZeroCrossControl'' must be ''UseLocalSettings'', ''EnableAll'' or ''DisableAll''.');
        end
        options.ZeroCrossControl = char(value);
      case configNames
        % Solver configuration: the engine checks the value and names the
        % field when it is wrong. Text is kept as text (choices); numbers as
        % numbers.
        if isstring(value)
          value = char(value);
        end
        if ~(ischar(value) || isnumeric(value))
          error('Nelson:nflow_engine:simArgs:solverConfig', '%s must be a number or a string.', name);
        end
        if isnumeric(value)
          value = double(value(:)');
        end
        options.(name) = value;
      otherwise
        warning('Nelson:nflow_engine:simIgnoredParameter', ...
          'sim: parameter ''%s'' is not supported and is ignored.', name);
    end
  end
end
%=============================================================================
function keys = sim_solver_config_keys()
  % Parameter name -> model field of the solver configuration (the table of
  % the engine, NFlowSolverConfig.hpp).
  keys = {'MaxOrder', 'maxOrder';
    'SolverJacobianMethodControl', 'solverJacobianMethodControl';
    'MaxConsecutiveZCs', 'maxConsecutiveZCs';
    'ConsecutiveZCsStepRelTol', 'consecutiveZCsStepRelTol';
    'MaxConsecutiveZCsMsg', 'maxConsecutiveZCsMsg';
    'MaxConsecutiveMinStep', 'maxConsecutiveMinStep';
    'EnableFixedStepZeroCrossing', 'enableFixedStepZeroCrossing';
    'OutputOption', 'outputOption';
    'OutputTimes', 'outputTimes';
    'Refine', 'refine'};
end
%=============================================================================
function [documentJson, baseDir] = sim_model_json(model)
  % A loaded model (handle or name) is snapshotted to a temp file; otherwise
  % the argument is treated as a .nflow file path. baseDir is the folder of
  % the model file ('' when unknown).
  baseDir = '';
  if isnumeric(model) && isscalar(model)
    documentJson = sim_snapshot(model);
    baseDir = sim_loaded_dir(model);
    return
  end
  if ~(ischar(model) || (isstring(model) && isscalar(model)))
    error('Nelson:nflow_engine:simArgs:modelANameAHandleA', 'model must be a name, a handle or a .nflow file path.');
  end
  name = char(model);
  if bdIsLoaded(name)
    documentJson = sim_snapshot(name);
    baseDir = sim_loaded_dir(name);
    return
  end
  filename = name;
  if ~isfile(filename)
    if ~endsWith(lower(filename), '.nflow')
      filename = [filename, '.nflow'];
    end
  end
  if ~isfile(filename)
    error('Nelson:nflow_engine:modelNotFound', ...
      'Model ''%s'' is not a loaded system nor an existing .nflow file.', name);
  end
  documentJson = fileread(filename);
  baseDir = fileparts(sim_absolute_path(filename));
end
%=============================================================================
function p = sim_absolute_path(p)
  if isempty(regexp(p, '^([A-Za-z]:)?[\\/]', 'once'))
    p = fullfile(pwd(), p);
  end
end
%=============================================================================
function d = sim_loaded_dir(model)
  d = '';
  try
    f = get_param(model, 'FileName');
    if (ischar(f) || isstring(f)) && ~isempty(char(f))
      d = fileparts(sim_absolute_path(char(f)));
    end
  catch
    d = '';
  end
end
%=============================================================================
function documentJson = sim_snapshot(model)
  % The loaded model as JSON; its file name and dirty flag are unchanged.
  documentJson = nelson.nflow.internal.modelJson(model);
end
%=============================================================================
function variables = sim_variables(document)
  % The on-disk 'variables' field is a text blob of 'name = expression' lines,
  % evaluated in order as the editor does: each line sees the names defined
  % above it (and pi, e), a blank line or a line starting with '#' is skipped,
  % and only finite real scalar results are kept. A sim-input object (struct)
  % passes through unchanged. Provisional: the compilation of the parameters
  % replaces it.
  variables = sim_parameters(document);
  if ~isfield(document, 'variables')
    return
  end
  raw = document.variables;
  if isstruct(raw)
    f = fieldnames(raw);
    for k = 1:numel(f)
      variables.(f{k}) = raw.(f{k});
    end
    return
  end
  if ~(ischar(raw) || isstring(raw))
    return
  end
  lines = strsplit(strrep(char(raw), char(13), ''), char(10));
  for k = 1:numel(lines)
    line = strtrim(lines{k});
    if isempty(line) || line(1) == '#'
      continue
    end
    idx = strfind(line, '=');
    if isempty(idx)
      continue
    end
    name = strtrim(line(1:idx(1) - 1));
    expr = strtrim(line(idx(1) + 1:end));
    if ~isempty(name) && name(1) == char(92)
      name = name(2:end);
    end
    if ~isvarname(name) || isempty(expr)
      continue
    end
    value = sim_eval_variable(expr, variables);
    if (isnumeric(value) || islogical(value)) && isscalar(value) && isreal(value) ...
        && isfinite(double(value))
      variables.(name) = double(value);
    end
  end
end
%=============================================================================
function value__ = sim_eval_variable(expr__, scope__)
  % Evaluates one variable expression with the names defined so far; a failing
  % expression gives NaN (the line is skipped, as in the editor).
  e = exp(1);
  names__ = fieldnames(scope__);
  for k__ = 1:numel(names__)
    eval([names__{k__}, ' = scope__.(names__{k__});']);
  end
  try
    value__ = eval(expr__);
  catch
    value__ = NaN;
  end
end
%=============================================================================
function variables = sim_parameters(document)
  % Typed model parameters ('parameters': name, value and optional dataType,
  % unit, min, max, description). The value is checked against min and max
  % and stored with its data type; an assignment of the same name in the
  % 'variables' text overrides it.
  variables = struct();
  if ~isfield(document, 'parameters') || isempty(document.parameters)
    return
  end
  list = document.parameters;
  if isstruct(list)
    list = num2cell(list);
  end
  for k = 1:numel(list)
    p = list{k};
    if ~isstruct(p) || ~isfield(p, 'name') || ~isfield(p, 'value')
      error('Nelson:nflow_engine:invalidParameter', 'Model parameter %d needs a name and a value.', k);
    end
    name = char(p.name);
    value = p.value;
    if iscell(value)
      value = cell2mat(value);
    end
    if islogical(value)
      value = double(value);
    end
    if ~isnumeric(value)
      error('Nelson:nflow_engine:invalidParameter:numericValue', 'Model parameter ''%s'' has no numeric value.', name);
    end
    value = double(value);
    if isfield(p, 'min') && ~isempty(p.min) && any(value(:) < double(p.min))
      error('Nelson:nflow_engine:parameterOutOfRange', ...
        'Model parameter ''%s'' is below its minimum %g.', name, double(p.min));
    end
    if isfield(p, 'max') && ~isempty(p.max) && any(value(:) > double(p.max))
      error('Nelson:nflow_engine:parameterOutOfRange:maximum', ...
        'Model parameter ''%s'' is above its maximum %g.', name, double(p.max));
    end
    if isfield(p, 'dataType') && ~isempty(p.dataType)
      value = sim_cast(value, char(p.dataType), name);
    end
    variables.(name) = value;
  end
end
%=============================================================================
function value = sim_cast(value, dataType, name)
  % The value as the data type stores it, in double precision.
  switch lower(dataType)
    case {'double', 'auto'}
    case 'single'
      value = double(single(value));
    case {'int8', 'int16', 'int32', 'int64', 'uint8', 'uint16', 'uint32', 'uint64'}
      cast = double(feval(lower(dataType), value));
      if any(cast(:) ~= value(:))
        error('Nelson:nflow_engine:parameterType', ...
          'Model parameter ''%s'' is not representable as %s.', name, dataType);
      end
      value = cast;
    case {'boolean', 'logical'}
      value = double(value ~= 0);
    otherwise
      error('Nelson:nflow_engine:parameterType:unsupported', ...
        'Model parameter ''%s'' has an unsupported data type ''%s''.', name, dataType);
  end
end
%=============================================================================
function value = sim_time_field(s, name, defaultValue)
  % Timing fields are numbers in the format: a text value is an error, never
  % a silent default.
  value = sim_field(s, name, defaultValue);
  if ~(isnumeric(value) && isscalar(value) && isreal(value))
    error('Nelson:nflow_engine:timeNotNumber', '''%s'' must be a number.', name);
  end
end
%=============================================================================
function value = sim_field(s, name, defaultValue)
  if isfield(s, name)
    value = s.(name);
  else
    value = defaultValue;
  end
end
%=============================================================================
function request = sim_forward_tol(request, document, options, field, optName)
  v = [];
  if isfield(document, field) && isnumeric(document.(field))
    v = document.(field);
  end
  if isfield(options, optName)
    v = options.(optName);
  end
  if ~isempty(v) && isnumeric(v) && isscalar(v) && isfinite(v) && v > 0
    request.(field) = double(v);
  end
end
%=============================================================================
function sim_report_warnings(result, label)
  % Run warnings of the engine (a substituted solver) become Nelson warnings.
  if ~isfield(result, 'warnings') || isempty(result.warnings)
    return
  end
  list = result.warnings;
  if isstruct(list)
    list = num2cell(list);
  end
  for k = 1:numel(list)
    w = list{k};
    if ~isstruct(w) || ~isfield(w, 'message')
      continue
    end
    code = 'simWarning';
    if isfield(w, 'code') && ~isempty(w.code)
      code = char(w.code);
    end
    warning(['Nelson:nflow_engine:', code], 'Simulation of ''%s'': %s.', label, char(w.message));
  end
end
%=============================================================================
function label = sim_model_label(model, document)
  if isfield(document, 'name') && ~isempty(document.name)
    label = char(document.name);
  elseif ischar(model) || (isstring(model) && isscalar(model))
    label = char(model);
  else
    label = 'model';
  end
end
%=============================================================================
