#!/usr/bin/env bash
set -eu

cd /app 2>/dev/null || true

# For recursive searching
shopt -s globstar


################# Helper functions #################
log() {
  printf "[entrypoint ${NODE_NAME}] %s\n" "$*"
}

# Escape for sed replacement
esc_sed_repl() { printf '%s' "$1" | sed 's/[\/&|]/\\&/g'; }

strip_name_flags() {
  printf '%s' "${1:-}" | sed -E 's/(^|[[:space:]])-(sname|name)[[:space:]]+[^[:space:]]+//g'
}

############### Define ENV variables needed from container configs ###############
# SCENARIO - The testcase scenario name to run - REQUIRED
# DEVICE_DIR - The top level directory containing device definitions (reursively searches subdirectories) - Default: /app/configs/builtin-test-suites/devices
# DEPLOY_DIR - The top level directory containing deployment definitions (reursively searches subdirectories) - Default: /app/configs/builtin-test-suites/deployments
# SCEN_DIR - The top level directory containing scenario definitions (reursively searches subdirectories) - Default: /app/configs/builtin-test-suites/testcases
# RUN_TAG - Common name for an execution - Default: Hostname stripped of non-alphanumeric characters
# RUN_TIMESTAMP - Timestamp for disambiguating runs - Default: YYYYMMDD_hhmmss
# OUT_DIR - In container results directory to map out to the host - Default: /app/out
# DIST_MODE - The Erlang language distribution mode, either sname or name - Default: sname (no DNS required)
# NODE_NAME - The base name for this node (erl short name) - Default: "runner_${RUN_TAG}"
# RELEASE_COOKIE - The Erlang cookie to use - Default: psmark_cookie
# NODE_HOSTNAME_OVERRIDE - The verbatim hostname to use for Erlang coordination if not the node hostname - OPTIONAL
# SYSTEM_LOG_DIR - The location for system logs which should be copied to the result output - OPTIONAL

SCENARIO="${SCENARIO:-}"
if [ -z "$SCENARIO" ]; then
  echo "SCENARIO environment variable not set!"
  exit
fi

DEVICE_DIR="${DEVICE_DIR:-/app/configs/builtin-test-suites/devices}"
if [ -z "$DEVICE_DIR" ]; then
  echo "DEVICE_DIR environment variable not set!"
  exit
fi

DEPLOY_DIR="${DEPLOY_DIR:-/app/configs/builtin-test-suites/deployments}"
if [ -z "$DEPLOY_DIR" ]; then
  echo "DEPLOY_DIR environment variable not set!"
  exit
fi

SCEN_DIR="${SCEN_DIR:-/app/configs/builtin-test-suites/testcases}"
if [ -z "$SCEN_DIR" ]; then
  echo "SCEN_DIR environment variable not set!"
  exit
fi

RUN_TAG="${RUN_TAG:-$(hostname | tr -cd 'a-zA-Z0-9')}"
RUN_TIMESTAMP="${RUN_TIMESTAMP:-$(date +%Y%m%d_%H%M%S)}"
OUT_DIR="${OUT_DIR:-/app/out}"
DIST_MODE="${DIST_MODE:-sname}"
_node_name_default="runner_${RUN_TAG}"
NODE_NAME="${NODE_NAME:-${_node_name_default}}"
RELEASE_COOKIE="${RELEASE_COOKIE:-psmark_cookie}"
NODE_HOSTNAME_OVERRIDE="${NODE_HOSTNAME_OVERRIDE:-}"
SYSTEM_LOG_DIR="${SYSTEM_LOG_DIR:-}"
BENCHMARK_ONLY="${BENCHMARK_ONLY:-false}"

# ENV variables for MQTT execution
# BROKER_HOST - Hostname/IP for the broker - Default: "mqtt"
# BROKER_PORT - Port for MQTT communication - Default: 1883
BROKER_HOST="${BROKER_HOST:-mqtt}"
BROKER_PORT="${BROKER_PORT:-1883}"

# Use environment variables to set other needed variables
RUN_OUT_DIR="${OUT_DIR%/}/${RUN_TAG}_${RUN_TIMESTAMP}"
ERLANG_DIST_MODE="$DIST_MODE"

if [ "$ERLANG_DIST_MODE" = "longnames" ]; then
  ERLANG_DIST_MODE="name"
fi

# Ensure NODE_NAME only contains all lowercase alphanumeric characters and '_'. Replace symbols with '_'
# It must also begin with a letter
NODE_NAME="$(printf '%s' "$NODE_NAME" | tr '[:upper:]' '[:lower:]' | sed 's/[^a-z0-9_]/_/g')"
case "$NODE_NAME" in [a-z]* ) : ;; * ) NODE_NAME="r_${NODE_NAME}" ;; esac

if [ -z "$NODE_NAME" ]; then
  echo "Invalid NODE_NAME!"
  exit
fi

# Calculate the hostname to use for Erlang coordination
DIST_HOSTNAME=$NODE_HOSTNAME_OVERRIDE
if [ -z "${DIST_HOSTNAME}" ]; then
  if [ "$ERLANG_DIST_MODE" = "sname" ]; then
    DIST_HOSTNAME="$(hostname -s)"
  else
    HOST_PART="$(hostname -s)"
    DOMAIN_PART="$(hostname -d 2>/dev/null || true)"
    [ -z "$DOMAIN_PART" ] && DOMAIN_PART="benchnet"
    FULL_HOSTNAME="${HOST_PART}.${DOMAIN_PART}"
    DIST_HOSTNAME="${FULL_HOSTNAME}"
  fi
fi

ERLANG_NODE_NAME=$NODE_NAME
if [ "$ERLANG_DIST_MODE" = "name" ]; then
  ERLANG_NODE_NAME="${NODE_NAME}@${DIST_HOSTNAME}"
fi

# Find scenario and check the protocol
SCENARIO_FILE=""
for file in $(find $SCEN_DIR -name *.scenario); do
  temp=$(grep -l -w $SCENARIO $file || echo "")
  if [ -n "$temp" ]; then
    SCENARIO_FILE=$temp
  fi
done

if [ -z "$SCENARIO_FILE" ]; then
  echo "SCENARIO ${SCENARIO} not found in $SCEN_DIR!"
  exit
fi
PROTOCOL=$(cat $SCENARIO_FILE | tr -d '[:blank:]{}' | grep "protocol," | cut -d',' -f2)
RESULTS_DIR=$(cat $SCENARIO_FILE | tr -d '[:blank:]{}"' | grep "output_dir," | cut -d',' -f2)

# Find PSMark binary
REL_ROOT="$(ls -d /app/_build/*/rel/psmark 2>/dev/null | head -n1 || true)"
[ -z "$REL_ROOT" ] && REL_ROOT="/app/_build/default/rel/psmark"
PSMARK_BIN="$REL_ROOT/bin/psmark"

if [ ! -x "$PSMARK_BIN" ]; then
  echo "ERROR release binary not found at $PSMARK_BIN"
  exit 1
fi

# Pull Erlang flags from container environment, make sure this script overwrites the "ERLANG_DIST_MODE"
: "${ERL_AFLAGS:=}"; : "${ELIXIR_ERL_OPTIONS:=}"
ERL_AFLAGS="$(strip_name_flags "$ERL_AFLAGS")"
ELIXIR_ERL_OPTIONS="$(strip_name_flags "$ELIXIR_ERL_OPTIONS")"

# Export all needed variables
export RUN_TAG RUN_TIMESTAMP RUN_OUT_DIR ERLANG_DIST_MODE NODE_NAME RELEASE_COOKIE DEVICE_DIR DEPLOY_DIR SCEN_DIR DIST_HOSTNAME PSMARK_BIN SCENARIO PROTOCOL SCENARIO_FILE ERLANG_NODE_NAME RESULTS_DIR SYSTEM_LOG_DIR
export ERL_AFLAGS ELIXIR_ERL_OPTIONS BENCHMARK_ONLY

###### Define functions which will be called as part of main ########
start_node_exporter() {
  if [ -x /usr/local/bin/node_exporter ]; then
    log "Starting node_exporter for metrics..."
    /usr/local/bin/node_exporter --collector.disable-defaults --collector.cpu --collector.meminfo > /dev/null 2>&1 &
    export NODE_EXPORTER_PID=$!
    log "Node exporter started with PID $NODE_EXPORTER_PID"
  else
    log "WARNING: node_exporter not found at /usr/local/bin/node_exporter"
  fi
}

stop_node_exporter() {
  if [ -n "${NODE_EXPORTER_PID:-}" ]; then
    kill "$NODE_EXPORTER_PID" 2>/dev/null || true
    log "Stopped node_exporter at PID $NODE_EXPORTER_PID"
  fi
}

stage_configs() {
  local work_root="/tmp/cfg_${NODE_NAME}_${RUN_TAG}"

  rm -rf "$work_root"
  mkdir -p "$work_root/devices" "$work_root/deployments" "$work_root/scenarios"

  cp -a "${DEVICE_DIR}/."     "$work_root/devices/"      2>/dev/null || true
  cp -a "${DEPLOY_DIR}/." "$work_root/deployments/"  2>/dev/null || true
  cp -a "${SCEN_DIR}/."   "$work_root/scenarios/"    2>/dev/null || true

  WORKING_SCEN_DIR="$work_root/scenarios"
  WORKING_DEPLOY_DIR="$work_root/deployments"
  WORKING_DEVICE_DIR="$work_root/devices"

  # Find working scenario file
  WORKING_SCENARIO_FILE=""
  for file in $(find $WORKING_SCEN_DIR -name *.scenario); do
    temp=$(grep -l -w $SCENARIO $file || echo "")
    if [ -n "$temp" ]; then
      WORKING_SCENARIO_FILE=$temp
    fi
  done

  if [ -z "$WORKING_SCENARIO_FILE" ]; then
    echo "WORKING SCENARIO ${WORKING_SCENARIO_FILE} not found in $WORKING_SCEN_DIR!"
    exit
  fi

  export WORKING_SCEN_DIR WORKING_DEPLOY_DIR WORKING_DEVICE_DIR WORKING_SCENARIO_FILE
  log "Working directories are:"
  log "   WORKING_SCEN_DIR=${WORKING_SCEN_DIR}"
  log "   WORKING_SCENARIO_FILE=${WORKING_SCENARIO_FILE}"
  log "   WORKING_DEPLOY_DIR=${WORKING_DEPLOY_DIR}"
  log "   WORKING_DEVICE_DIR=${WORKING_DEVICE_DIR}"
}

# Compute host prefix mapping: runnerMQTT{N} / runnerDDS{N} 
host_prefix_autodetect() {
  # Allow override
  [ -n "${HOST_PREFIX:-}" ] && { printf '%s' "$HOST_PREFIX"; return; }
  # Default: strip trailing digits from container hostname
  hp="$(hostname | sed 's/[0-9][0-9]*$//')"
  # Fallbacks if ran outside compose
  if [ -z "$hp" ]; then
    if [ "$PROTOCOL" = "dds" ]; then hp="runnerDDS"; else hp="runnerMQTT"; fi
  fi
  printf '%s' "$hp"
}

# Replace hostnames per runner, whitespace tolerant, and correct prefix 
patch_hostnames_in_scenarios() {
  [ -d "$WORKING_SCEN_DIR" ] || return 0

  # Domain suffix only for -name (longnames)
  DOMAIN_PART="$(hostname -d 2>/dev/null || true)"
  [ -z "$DOMAIN_PART" ] && DOMAIN_PART="benchnet"
  case "$ERLANG_DIST_MODE" in
    name|longnames) FQDN_SUFFIX=".${DOMAIN_PART}";;
    *)              FQDN_SUFFIX="";;
  esac

  HOST_PREFIX="$(host_prefix_autodetect)"
  export FQDN_SUFFIX HOST_PREFIX

  for f in "$WORKING_SCEN_DIR"/**/*.scenario; do
    [ -f "$f" ] || continue

    # 1) Explicit placeholders: REPLACE_RUNNER{n}_HOSTNAME → runner{MQTT/DDS}{n}[.domain]
    perl -0777 -pe '
      my $suf = $ENV{FQDN_SUFFIX} // "";
      my $pfx = $ENV{HOST_PREFIX} // "runner";
      for my $n (1..8) {
        my $host = $pfx.$n.$suf;
        s/(\x27)REPLACE_RUNNER${n}_HOSTNAME\1/$1$host$1/g;  # single-quoted
        s/(")REPLACE_RUNNER${n}_HOSTNAME\1/$1$host$1/g;     # double-quoted
      }
    ' "$f" > "$f.tmp" && mv "$f.tmp" "$f"

    # 2) Scoped REPLACE_HOSTNAME inside runner blocks → runner{MQTT/DDS}{n}[.domain]
    perl -0777 -pe '
      my $suf = $ENV{FQDN_SUFFIX} // "";
      my $pfx = $ENV{HOST_PREFIX} // "runner";

      my @lines = split /\n/;
      my $runner = 0;
      my $brace_depth = 0;
      my $runner_depth = -1;

      sub host_for { my $n = shift; return $pfx.$n.$suf; }

      for (@lines) {
        # Update depth approximately (good enough for these files)
        my $opens  = () = /\{/g;
        my $closes = () = /\}/g;

        # Detect entering a runner block (e.g., "{ runner3 ,", "{runner2,", "runner4 =>", "\"runner1\"", etc.)
        if (!$runner) {
          if (/\{\s*runner([1-8])\s*,/ || /\brunner([1-8])\b\s*=>/ || /"runner([1-8])"/ || /\brunner([1-8])\b\s*:/) {
            $runner = $1;
            $runner_depth = $brace_depth + $opens - $closes; # depth at this line
          }
        }

        if ($runner) {
          my $h = host_for($runner);
          s/(\x27)REPLACE_HOSTNAME\1/$1$h$1/g;   # 'REPLACE_HOSTNAME'
          s/(")REPLACE_HOSTNAME\1/$1$h$1/g;      # "REPLACE_HOSTNAME"
          s/\bREPLACE_HOSTNAME\b/$h/g;           # bare
        }

        # Move depth after replacements
        $brace_depth += $opens - $closes;

        # If we left the runner block, clear
        if ($runner && $brace_depth < $runner_depth) {
          $runner = 0; $runner_depth = -1;
        }
      }
      $_ = join("\n", @lines);
    ' "$f" > "$f.tmp" && mv "$f.tmp" "$f"
  done

  # Guardrail: fail if any placeholders remain (but only check relevant ones)
  if [ "$PROTOCOL" = "dds" ]; then
    targets=$(ls "$WORKING_SCEN_DIR"/dds_*.scenario 2>/dev/null || true)
    if [ -n "$targets" ] && grep -R -n -E "REPLACE_(HOSTNAME|RUNNER[1-8]_HOSTNAME)" $targets >/dev/null; then
      log "ERROR: hostname placeholder(s) still present in DDS scenarios:"
      grep -R -n -E "REPLACE_(HOSTNAME|RUNNER[1-8]_HOSTNAME)" $targets || true
      exit 1
    fi
  else
    # MQTT: check hostname placeholders and broker placeholder in mqtt_* files
    targets=$(ls "$WORKING_SCEN_DIR"/mqtt_*.scenario 2>/dev/null || true)
    if [ -n "$targets" ] && grep -R -n -E "REPLACE_(HOSTNAME|RUNNER[1-8]_HOSTNAME|BROKER_IP)" $targets >/dev/null; then
      log "ERROR: placeholder(s) still present in MQTT scenarios:"
      grep -R -n -E "REPLACE_(HOSTNAME|RUNNER[1-8]_HOSTNAME|BROKER_IP)" $targets || true
      exit 1
    fi
  fi
  log "Hostnames patched in scenarios"
}

# Replace hostnames per runner, whitespace tolerant, and correct prefix 
patch_hostnames_in_dds_config() {

  FQDN="$(hostname -f 2>/dev/null || true)"
  sed -i -e "s/REPLACE_LOCAL_HOSTNAME/${FQDN}/g" /app/configs/dds_configs/*.ini || true
 
  log "Hostnames patched in DDS config"
}

# If scenario lists specific runners, idle if not listed
maybe_become_idle_if_not_listed() {

  # Quick override: keep only the first N runners (by numeric suffix)
  if [ -n "${MAX_RUNNERS:-}" ]; then
    local idx; idx="$(printf '%s' "$NODE_NAME" | sed -nE 's/.*([0-9]+)$/\1/p')"
    [ -z "$idx" ] && idx=1
    if [ "$idx" -gt "$MAX_RUNNERS" ]; then
      log "MAX_RUNNERS=$MAX_RUNNERS and my index=$idx -> idling."
      tail -f /dev/null & wait
    fi
  fi

  # Treat scenario as "explicit" if it names any runner1..runner5 anywhere:
  if grep -Eq "runner[1-8]@|\"runner[1-8]\"|'runner[1-8]'|(^|[^[:alnum:]_])runner[1-8]([^[:alnum:]_]|$)" "$WORKING_SCENARIO_FILE"; then
    # Participate only if THIS runner is referenced (long, short, quoted, or bare)
    if grep -Fq "${ERLANG_NODE_NAME}" "$WORKING_SCENARIO_FILE" || \
       grep -Fq "${DIST_HOSTNAME}" "$WORKING_SCENARIO_FILE" || \
       grep -Fq "\"${DIST_HOSTNAME}\"" "$WORKING_SCENARIO_FILE" || \
       grep -Fq "\"${NODE_NAME}\"" "$WORKING_SCENARIO_FILE" || \
       grep -Fq "'${NODE_NAME}'"  "$WORKING_SCENARIO_FILE" || \
       grep -Eq "(^|[^[:alnum:]_])${NODE_NAME}([^[:alnum:]_]|$)" "$WORKING_SCENARIO_FILE"
    then
      log "Scenario references this node; participating in benchmarking!"
      return 0
    else
      log "Scenario lists specific runners but not this node; exiting and will not participate in benchmarking."
      exit
    fi
  else
    log "No specific runners referenced in ${SCENARIO}; participating in benchmarking!"
  fi
}

# Only patch broker for MQTT
patch_broker_in_scenarios() {
  if [ -d "$WORKING_SCEN_DIR" ]; then
    bh="$(esc_sed_repl "$BROKER_HOST")"
    for f in "$WORKING_SCEN_DIR"/**/*.scenario; do
      [ -f "$f" ] || continue
      sed -i -r "s|^[[:space:]]*host[[:space:]]*=[[:space:]]*\"[^\"]*\"|host = \"${bh}\"|g" "$f" || true
      sed -i -r "s|^[[:space:]]*hostname[[:space:]]*=[[:space:]]*\"[^\"]*\"|hostname = \"${bh}\"|g" "$f" || true
      sed -i -r "s|^[[:space:]]*port[[:space:]]*=[[:space:]]*[0-9]+|port = ${BROKER_PORT}|g" "$f" || true
      # In case files use the old placeholder style:
      sed -i "s/\"REPLACE_BROKER_IP\"/\"${BROKER_HOST}\"/g; s/'REPLACE_BROKER_IP'/'${BROKER_HOST}'/g" "$f" || true
    done
    log "Broker patched in mqtt_* scenarios host=${BROKER_HOST} port=${BROKER_PORT}"
  else
    log "WARNING: scenario dir $WORKING_SCEN_DIR not found"
  fi
}

patch_node_base_everywhere() {
  local nb="$NODE_NAME"

  if [ -d "$WORKING_SCEN_DIR" ]; then
    for f in "$WORKING_SCEN_DIR"/**/*.scenario; do
      [ -f "$f" ] || continue
      sed -i -E \
        -e 's/(node[_-]?base[[:space:]]*(=|:)[[:space:]]*")[^"]*"/\1'"$nb"'"/g' \
        -e 's/"runner1_([^"]+)"/"'"$nb"'_\1"/g' \
        -e 's/runner1@/'"$nb"'@/g' \
        "$f" || true
    done
  fi
  log "Node base set to ${nb} in configs/scenarios"
}

create_app_config() {
  local config_path="${REL_ROOT}/releases/${REL_VSN}/sys.config"

  cat > "$config_path" << EOF
[
  {psmark, [
    {node_name, ${NODE_NAME}},
    {device_definitions_directory, "$WORKING_DEVICE_DIR"},
    {deployment_definitions_directory, "$WORKING_DEPLOY_DIR"},
    {scenario_definitions_directory, "$WORKING_SCEN_DIR"},
    {selected_scenario, ${SCENARIO}},
    {benchmark_only, ${BENCHMARK_ONLY}}
  ]}
].
EOF
  log "Created sys.config with selected_scenario=${SCENARIO}"
  cat $config_path
}

# metrics helpers 
to_csv() {
  src="$1"
  dir="$(dirname "$src")"
  base="$(basename "$src")"
  if [ "$base" = "metrics.out" ]; then
    dest="${dir}/metrics_out.csv"
  else
    case_prefix="$(printf '%s' "$base" | sed 's/^metrics\.out\./metrics_out./')"
    if printf '%s' "$base" | grep -q '^metrics\.out\.'; then
      dest="${dir}/${case_prefix}.csv"
    else
      dest="${src}.csv"
    fi
  fi
  if [ ! -s "$src" ]; then
    printf "metric,value\n" > "$dest"
    return 0
  fi
  awk '
    function ltrim(s){sub(/^[ \t\r\n]+/,"",s);return s}
    function rtrim(s){sub(/[ \t\r\n]+$/,"",s);return s}
    function trim(s){return rtrim(ltrim(s))}
    BEGIN{OFS=",";print "source_metric","value"}
    {
      line=$0; c=index(line,":"); e=index(line,"="); sep=0
      if(c>0 && e>0){sep=(c<e)?c:e}else if(c>0){sep=c}else if(e>0){sep=e}
      if(sep>0){ key=trim(substr(line,1,sep-1)); val=trim(substr(line,sep+1)); gsub(/"/,"\"\"",val); print key,"\"" val "\"" }
      else { gsub(/"/,"\"\"",line); print "raw","\"" line "\"" }
    }' "$src" > "$dest"
}

convert_all_metrics() {
  index_csv="${RUN_OUT_DIR}/metrics_index.csv"
  mkdir -p "$RUN_OUT_DIR"
  printf "source,metric,value\n" > "$index_csv"
  find "$RUN_OUT_DIR" -type f \( -name 'metrics.out' -o -name 'metrics.out.*' \) 2>/dev/null | while read -r src
  do
    to_csv "$src"
    dir="$(dirname "$src")"
    base="$(basename "$src")"
    if [ "$base" = "metrics.out" ]; then
      dest="${dir}/metrics_out.csv"
    else
      dest_guess="${dir}/$(printf '%s' "$base" | sed 's/^metrics\.out\./metrics_out./').csv"
      if [ -f "$dest_guess" ]; then dest="$dest_guess"; else dest="${src}.csv"; fi
    fi
    rel="${src#${RUN_OUT_DIR}/}"
    if [ -f "$dest" ]; then
      tail -n +2 "$dest" | awk -v s="$rel" -F, 'BEGIN{OFS=","} {print s,$1,$2}' >> "$index_csv"
    fi
  done
  log "CSV export complete ${index_csv}"
}

bundle_to_out_dir() {

  # Find the latest results directory
  local latest_result
  latest_result=$(ls -dt "$RESULTS_DIR"/run_* 2>/dev/null | head -1)

  if [ -z "$latest_result" ] || [ ! -d "$latest_result" ]; then
    log "No results directory found, skipping system log copy"
    return 0
  fi

  # Copy benchmarking results
  cp -r $latest_result $RUN_OUT_DIR

  # Now copy system logs
  if [ -z "$SYSTEM_LOG_DIR" ] || [ ! -d "$SYSTEM_LOG_DIR" ]; then
    log "No system log directory configured or found, skipping system log copy"
    return 0
  fi

  local system_logs_dest="$latest_result/system_logs"
  mkdir -p "$system_logs_dest"

  # Copy all log files from broker log directory
  if cp -r "$SYSTEM_LOG_DIR"/* "$system_logs_dest/" 2>/dev/null; then
    log "Copied system logs to $system_logs_dest"
  else
    log "No system logs found to copy"
  fi
}

on_term() {
  log "SIGTERM received stopping"
  kill -TERM "$APP_PID" 2>/dev/null || true
  wait "$APP_PID" 2>/dev/null || true
  convert_all_metrics
  exit 0
}
on_int() {
  log "SIGINT received stopping"
  kill -INT "$APP_PID" 2>/dev/null || true
  wait "$APP_PID" 2>/dev/null || true
  convert_all_metrics
  exit 130
}

####### MAIN LOGIC #########
main() {

  mkdir -p "$RUN_OUT_DIR"

  start_node_exporter

  # Since we may need to patch the configs with IPs/hostnames/etc, we stage them to a temp location
  # This call defines WORKING_SCEN_DIR, WORKING_DEPLOY_DIR and WORKING_DEVICE_DIR and exports them
  stage_configs

  REL_VSN="$(basename "$(ls -d "${REL_ROOT}/releases"/*/ 2>/dev/null | sort | tail -n1)")"
  export REL_VSN
  log "Found PSMark release version: ${REL_VSN}"

  find "$REL_ROOT/releases" -type f -name vm.args -exec sh -c 'echo "--- {} ---"; head -n 20 "{}"' \; || true

  # Update MQTT scenarios to reflect the proper IP/port
  patch_broker_in_scenarios

  patch_hostnames_in_scenarios
  
  # Check to see if this node actually needs to run
  maybe_become_idle_if_not_listed

  patch_node_base_everywhere

  # Ensure erlang config is correct
  create_app_config

  if [ "$PROTOCOL" = "dds" ]; then
    # Make logging dir
    mkdir -p "/app/logs"
    
    patch_hostnames_in_dds_config

    # If opendds, need to source the setenv.sh script
    nif_lib=$(cat $SCENARIO_FILE | tr -d '[:blank:]{}"' | grep "nif_full_path," | cut -d',' -f2)

    if [[ "$nif_lib" == *"opendds"* ]]; then
      source /opt/OpenDDS-3.33.0/setenv.sh
    fi

    log "Starting psmark (DDS) as ${NODE_NAME}@$(hostname) scenario=${SCENARIO} pwd=`pwd`"
  else
    log "Starting psmark (MQTT) as ${NODE_NAME}@$(hostname) broker=${BROKER_HOST}:${BROKER_PORT} scenario=${SCENARIO} pwd=`pwd`"
  fi

  cat $WORKING_SCENARIO_FILE

  set +e
  export RELX_REPLACE_OS_VARS=true
  VM_ARGS_PATH="${REL_ROOT}/releases/${REL_VSN}/vm.args"
  VM_ARGS_SRC="${REL_ROOT}/releases/${REL_VSN}/vm.args.src"
  mkdir -p "$(dirname "$VM_ARGS_PATH")"

  {
    echo "-kernel inet_dist_listen_min 15000"
    echo "-kernel inet_dist_listen_max 15010"
    echo "+Bd"
    echo "-setcookie ${RELEASE_COOKIE}"
    if [ "${ERLANG_DIST_MODE}" = "name" ]; then
      echo "-name ${ERLANG_NODE_NAME}"
    else
      echo "-sname ${ERLANG_NODE_NAME}"
    fi
  } > "$VM_ARGS_PATH"
  cp -f "$VM_ARGS_PATH" "$VM_ARGS_SRC" 2>/dev/null || true

  log "Created vm.args with content:"
  while IFS= read -r line; do log "  $line"; done < "$VM_ARGS_PATH"

  log "Running: $PSMARK_BIN foreground"

  # Create a temp file to capture output for monitoring
  APP_LOG="/tmp/psmark_output_$$.log"
  : > "$APP_LOG"

  # Start the app, writing to log file
  "$PSMARK_BIN" foreground >> "$APP_LOG" 2>&1 &
  APP_PID="$!"
  log "Started psmark with PID $APP_PID"

  # Tail the log file to show output in docker logs
  tail -f "$APP_LOG" &
  TAIL_PID="$!"

  # Background monitor: watch for "Exiting Benchmark" and kill if VM doesn't exit
  (
    while kill -0 "$APP_PID" 2>/dev/null; do
      if grep -q "Exiting Benchmark" "$APP_LOG" 2>/dev/null; then
        sleep 5  # Give the VM a chance to exit gracefully
        if kill -0 "$APP_PID" 2>/dev/null; then
          echo "[entrypoint] Benchmark finished but VM still running - sending SIGTERM"
          kill -TERM "$APP_PID" 2>/dev/null || true
          sleep 2
          if kill -0 "$APP_PID" 2>/dev/null; then
            echo "[entrypoint] VM still running - sending SIGKILL"
            kill -KILL "$APP_PID" 2>/dev/null || true
          fi
        fi
        break
      fi
      sleep 2
    done
  ) &
  MONITOR_PID="$!"

  trap on_term TERM
  trap on_int INT
  wait "$APP_PID"
  APP_RC="$?"

  # Clean up monitor and tail
  kill "$MONITOR_PID" 2>/dev/null || true
  kill "$TAIL_PID" 2>/dev/null || true
  rm -f "$APP_LOG"

  set -e
  log "psmark exited with code ${APP_RC} converting metrics"
  convert_all_metrics #TODO VERIFY
  bundle_to_out_dir
  log "Done"

  stop_node_exporter

  exit "$APP_RC"
}

# Log environment variables
log "========= ENV Configuration ========="
log "SCENARIO: ${SCENARIO}"
log "SCENARIO_FILE: ${SCENARIO_FILE}"
log "PROTOCOL: ${PROTOCOL}"
log "DEVICE_DIR: ${DEVICE_DIR}"
log "DEPLOY_DIR: ${DEPLOY_DIR}"
log "SCEN_DIR: ${SCEN_DIR}"
log "NODE_NAME: ${NODE_NAME}"
log "DIST_HOSTNAME: ${DIST_HOSTNAME}"
log "RUN_TAG: ${RUN_TAG}"
log "RUN_TIMESTAMP: ${RUN_TIMESTAMP}"
log "RUN_OUT_DIR: ${RUN_OUT_DIR}"
log "ERLANG_DIST_MODE: ${ERLANG_DIST_MODE}"
log "ERLANG_NODE_NAME: ${ERLANG_NODE_NAME}"
log "RELEASE_COOKIE: ${RELEASE_COOKIE}"
log "BENCHMARK_ONLY: ${BENCHMARK_ONLY}"
log "PSMARK_BIN: ${PSMARK_BIN}"
log "====================================="

main "$@"