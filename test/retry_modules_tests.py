"""Replay hosted runner failures without sleeping or contacting GitHub."""

from pathlib import Path
import sys
import unittest
from unittest.mock import patch

sys.path.insert(0, str(Path(__file__).resolve().parents[1] / '.github/scripts'))
import retry_modules


class RetryModulesTests(unittest.TestCase):
    def setUp(self):
        self.run_info = dict(run_attempt=1, status='completed', conclusion='failure',
                             head_sha='abc')
        self.main = 'abc'
        self.jobs = [
            dict(id=1, conclusion='success', runner_name='linux'),
            dict(id=2, conclusion='cancelled', runner_name=''),
            dict(id=3, conclusion='skipped', runner_name=None),
        ]
        self.annotations = [
            dict(annotation_level='failure', message=(
                'The job was not acquired by Runner of type hosted even after multiple attempts')),
            dict(annotation_level='notice', message='Due to capacity constraints, jobs '
                 'targeting macOS arm64 runners may experience longer queue times.'),
        ]
        self.posts = []
        self.delays = []
        self.polls = []
        self.after_wait = None
        self.job_count = None

    def api(self, path, method='GET'):
        if method == 'POST':
            self.assertEqual(path, 'actions/runs/42/rerun-failed-jobs')
            self.posts.append(self.run_info['run_attempt'])
            self.run_info['run_attempt'] += 1
            return
        self.assertEqual(method, 'GET')
        if path == 'actions/runs/42':
            if self.posts and self.polls:
                state = self.polls.pop(0)
                if not self.polls:
                    self.run_info = state
                return state
            return self.run_info.copy()
        if path == 'commits/main':
            return {'sha': self.main}
        if path == 'actions/runs/42/jobs?per_page=100':
            return {'total_count': self.job_count or len(self.jobs), 'jobs': self.jobs}
        if path == 'check-runs/2/annotations?per_page=100':
            return self.annotations
        self.fail(path)

    def sleep(self, seconds):
        if seconds == 30:
            return
        self.delays.append(seconds)
        if self.after_wait:
            self.after_wait()

    def retry(self):
        with patch.object(retry_modules, 'api', self.api), patch.object(
                retry_modules.time, 'sleep', self.sleep):
            retry_modules.run(42, 1)

    def test_only_failed_jobs_and_three_delays(self):
        self.retry()
        self.assertEqual(self.delays, [600, 1800, 3600])
        self.assertEqual(self.posts, [1, 2, 3])

    def test_wait_for_next_attempt_and_stop_on_success(self):
        self.polls = [self.run_info.copy(),
                      dict(self.run_info, run_attempt=2, status='in_progress', conclusion=None),
                      dict(self.run_info, run_attempt=2, conclusion='success')]
        self.retry()
        self.assertEqual(self.delays, [600])
        self.assertEqual(self.posts, [1])

    def test_notice_alone_does_not_prove_runner_failure(self):
        self.annotations.pop(0)
        self.retry()
        self.assertEqual(self.delays, [])
        self.assertEqual(self.posts, [])

    def test_build_failure_alongside_capacity_failure(self):
        self.jobs.append(dict(id=4, conclusion='failure', runner_name='windows'))
        self.retry()
        self.assertEqual(self.posts, [])

    def test_manual_cancellation(self):
        self.run_info['conclusion'] = 'cancelled'
        self.retry()
        self.assertEqual(self.posts, [])

    def test_incomplete_job_list(self):
        self.job_count = len(self.jobs) + 1
        self.retry()
        self.assertEqual(self.posts, [])

    def test_no_retry_after_fourth_attempt(self):
        with patch.object(retry_modules, 'api') as api:
            retry_modules.run(42, 4)
            api.assert_not_called()

    def test_allocated_runner_is_not_retried(self):
        self.jobs[1]['runner_name'] = 'macOS'
        self.retry()
        self.assertEqual(self.posts, [])

    def test_newer_attempt_during_polling(self):
        self.polls = [dict(self.run_info, run_attempt=3)]
        self.retry()
        self.assertEqual(self.posts, [1])

    def test_new_main_while_waiting(self):
        self.after_wait = lambda: setattr(self, 'main', 'new')
        self.retry()
        self.assertEqual(self.posts, [])

    def test_manual_rerun_while_waiting(self):
        self.after_wait = lambda: self.run_info.update(run_attempt=2)
        self.retry()
        self.assertEqual(self.posts, [])


if __name__ == '__main__':
    unittest.main()
