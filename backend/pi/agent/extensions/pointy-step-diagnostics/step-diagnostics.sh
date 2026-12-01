set -euo pipefail

step=$1
tail_lines=${2:-200}
ledger_dir=${POINTY_RUN_LEDGER_DIR:-}

if ! [[ "$step" =~ ^[0-9]+$ ]]; then
	printf 'Invalid step id: %s\n' "$step" >&2
	exit 1
fi

if ! [[ "$tail_lines" =~ ^[0-9]+$ ]]; then
	printf 'Invalid tailLines: %s\n' "$tail_lines" >&2
	exit 1
fi

if [ -z "$ledger_dir" ] || [ ! -d "$ledger_dir" ]; then
	printf 'Run ledger directory is not available in this session.\n'
	exit 0
fi

summary_file="$ledger_dir/by-step/$step.txt"
if [ ! -f "$summary_file" ]; then
	printf 'No recorded run diagnostics found in the ledger for step %s.\n' "$step"
	exit 0
fi

cat "$summary_file"

log_rel=""
while IFS= read -r line; do
	case $line in
	"log_file: "*)
		log_rel=${line#"log_file: "}
		;;
	esac
done <"$summary_file"

if [ -n "$log_rel" ] && [[ "$log_rel" == logs/* ]] && [ -f "$ledger_dir/$log_rel" ]; then
	log_path="$ledger_dir/$log_rel"
	total_lines=$(wc -l <"$log_path")
	printf '\n--- raw log (%s lines, %s) ---\n' "$total_lines" "$log_path"
	if [ "$tail_lines" = "0" ] || [ "$total_lines" -le "$tail_lines" ]; then
		cat "$log_path"
	else
		printf '[showing last %s lines; call step_diagnostics with tailLines=0 or inspect %s directly for full output]\n' "$tail_lines" "$log_path"
		tail -n "$tail_lines" "$log_path"
	fi
fi
