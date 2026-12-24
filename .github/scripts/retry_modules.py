"""Retry prebuilt module jobs only when GitHub could not assign a runner."""

import json
import os
import subprocess
import time


BACKOFF_SECONDS = {1: 600, 2: 1800, 3: 3600}
NO_RUNNER = "The job was not acquired by Runner of type hosted even after multiple attempts"


def api(path, method="GET"):
    endpoint = f"repos/{os.environ['GH_REPO']}/{path}"
    output = subprocess.check_output(["gh", "api", "--method", method, endpoint])
    if method == "GET":
        return json.loads(output)


def only_runner_failures(run_path):
    page = api(f"{run_path}/jobs?per_page=100")
    jobs = page["jobs"]
    # Never retry a partial list that could hide another failure.
    if len(jobs) != page["total_count"]:
        return False
    retry = False
    for job in jobs:
        if job["conclusion"] in ("success", "skipped"):
            continue
        if job["conclusion"] not in ("cancelled", "failure") or job["runner_name"]:
            return False
        annotations = api(f"check-runs/{job['id']}/annotations?per_page=100")
        if not any(note["annotation_level"] == "failure" and NO_RUNNER in note["message"]
                   for note in annotations):
            return False
        retry = True
    return retry


def current_failure(run_path, attempt):
    state = api(run_path)
    return (
        state["run_attempt"] == attempt
        and state["status"] == "completed"
        and state["conclusion"] == "failure"
        and state["head_sha"] == api("commits/main")["sha"]
    )


def run(run_id, attempt):
    run_path = f"actions/runs/{run_id}"
    while attempt in BACKOFF_SECONDS:
        if not current_failure(run_path, attempt) or not only_runner_failures(run_path):
            print(f"Run {run_id} attempt {attempt} does not qualify for retry.")
            return

        delay = BACKOFF_SECONDS[attempt]
        print(f"Waiting {delay} seconds before retrying run {run_id}.", flush=True)
        time.sleep(delay)
        # A manual rerun or a new push may have superseded this attempt.
        if not current_failure(run_path, attempt):
            print("The failed attempt is no longer current.")
            return
        api(f"{run_path}/rerun-failed-jobs", method="POST")
        attempt += 1
        print(f"Requested attempt {attempt} for run {run_id}.", flush=True)
        if attempt not in BACKOFF_SECONDS:
            return

        # GitHub can briefly return the previous attempt after accepting
        # the POST. Follow the same run rather than relying on another event.
        while True:
            time.sleep(30)
            state = api(run_path)
            if state["run_attempt"] > attempt:
                return
            if state["run_attempt"] == attempt and state["status"] == "completed":
                break


if __name__ == "__main__":
    run(int(os.environ["RUN_ID"]), int(os.environ["RUN_ATTEMPT"]))
