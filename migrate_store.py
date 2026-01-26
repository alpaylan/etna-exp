#!/usr/bin/env python3
"""
Migrate store.json to store.jsonl format.

Old format (store.json):
{
  "path": "...",
  "experiments": [...],
  "snapshots": [...],
  "metrics": [
    {"data": {...}, "experiment_id": "..."},
    ...
  ]
}

New format (store.jsonl):
{"data": {...}, "hash": "..."}
{"data": {...}, "hash": "..."}
...
"""

import json
import sys

def migrate(input_path, output_path):
    print(f"Reading from {input_path}...")
    with open(input_path, 'r') as f:
        store = json.load(f)

    metrics = store.get('metrics', [])
    print(f"Found {len(metrics)} metrics to migrate")

    print(f"Writing to {output_path}...")
    with open(output_path, 'w') as f:
        for i, metric in enumerate(metrics):
            # Convert experiment_id to hash
            new_metric = {
                'data': metric['data'],
                'hash': metric.get('experiment_id', metric.get('hash', ''))
            }
            f.write(json.dumps(new_metric, separators=(',', ':')) + '\n')

            if (i + 1) % 1000 == 0:
                print(f"  Processed {i + 1} metrics...")

    print(f"Migration complete! {len(metrics)} metrics written to {output_path}")

if __name__ == '__main__':
    input_path = '/Users/akeles/Programming/projects/PbtBenchmark/etna2/exp/store.json'
    output_path = '/Users/akeles/Programming/projects/PbtBenchmark/etna2/exp/store.jsonl'
    migrate(input_path, output_path)
