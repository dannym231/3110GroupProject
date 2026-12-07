#!/usr/bin/env python3
"""Validate one gallery entry. Exit 0 for success, 1 for invalid, 2 for setup error."""

import argparse
import json
from pathlib import Path
import sys

try:
    import yaml
    from jsonschema import Draft202012Validator, FormatChecker
except ImportError:
    print("Install dependencies with: python -m pip install -r requirements.txt",
          file=sys.stderr)
    sys.exit(2)


class GalleryLoader(yaml.SafeLoader):
    """Reject duplicate fields and non-string mapping keys instead of losing data."""

    def construct_mapping(self, node, deep=False):
        mapping = {}
        for key_node, value_node in node.value:
            key = self.construct_object(key_node, deep=deep)
            if not isinstance(key, str):
                raise yaml.constructor.ConstructorError(
                    None, None, "field names must be strings", key_node.start_mark
                )
            if key in mapping:
                raise yaml.constructor.ConstructorError(
                    None, None, f"duplicate field: {key}", key_node.start_mark
                )
            mapping[key] = self.construct_object(value_node, deep=deep)
        return mapping


def field_path(parts):
    result = "entry"
    for part in parts:
        result += f"[{part}]" if isinstance(part, int) else f".{part}"
    return result


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("entry", type=Path, help="path to gallery.yaml")
    args = parser.parse_args()
    schema_path = Path(__file__).with_name("gallery.schema.json")
    try:
        schema = json.loads(schema_path.read_text(encoding="utf-8"))
        Draft202012Validator.check_schema(schema)
    except (OSError, ValueError) as error:
        print(f"Cannot read gallery schema: {error}", file=sys.stderr)
        return 2

    try:
        entry = yaml.load(args.entry.read_text(encoding="utf-8"), Loader=GalleryLoader)
    except (OSError, UnicodeError) as error:
        print(f"{args.entry}: cannot read file: {error}", file=sys.stderr)
        return 1
    except yaml.YAMLError as error:
        mark = getattr(error, "problem_mark", None)
        location = f":{mark.line + 1}:{mark.column + 1}" if mark else ""
        problem = getattr(error, "problem", None) or type(error).__name__
        print(f"{args.entry}{location}: YAML error: {problem}", file=sys.stderr)
        return 1

    validator = Draft202012Validator(schema, format_checker=FormatChecker())
    errors = list(validator.iter_errors(entry))
    for error in errors:
        print(f"{args.entry}: {field_path(error.absolute_path)}: {error.message}",
              file=sys.stderr)
    if errors:
        return 1
    print(f"{args.entry}: valid gallery structure. Check your content and links too.")
    return 0


if __name__ == "__main__":
    sys.exit(main())
