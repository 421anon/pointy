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

cause=""
log_rel=""
while IFS= read -r line; do
	case $line in
	"log_file: "*)
		log_rel=${line#"log_file: "}
		;;
	"cause: "*)
		cause=${line#"cause: "}
		printf '%s\n' "$line"
		;;
	*)
		printf '%s\n' "$line"
		;;
	esac
done <"$summary_file"

if [ "$cause" = "platform" ]; then
	printf '\nThis is a platform problem, not a problem with the step. Do not change the step; tell the user that the platform could not run it and that they can run the step again later.\n'
fi

case "$cause" in
step | upstream\ step\ *)
	if [ -n "$log_rel" ] && [[ "$log_rel" == logs/* ]] && [ -f "$ledger_dir/$log_rel" ]; then
		log_path="$ledger_dir/$log_rel"
		total_lines=$(wc -l <"$log_path")
		if [ "$tail_lines" = "0" ] || [ "$total_lines" -le "$tail_lines" ]; then
			printf '\n--- build log (%s lines) ---\n' "$total_lines"
			cat "$log_path"
		else
			printf '\n--- build log tail (%s of %s lines) ---\n' "$tail_lines" "$total_lines"
			tail -n "$tail_lines" "$log_path"
		fi
	fi
	;;
esac
