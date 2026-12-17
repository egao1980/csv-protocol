# Generator for nonnumeric.txt: what Python's csv QUOTE_NONNUMERIC reader
# makes of each unquoted field (float(field)), or "error" when it raises.
# Run: uv run python -I tests/fixtures/gen-nonnumeric.py > tests/fixtures/nonnumeric.txt
import csv, io, sys

fields = ["1", "-2", "+3", "007", "2.5", "-.5", "1.", "1e3", "1.5E-2", "0.1",
          "0.30000000000000004", "1.7976931348623157e308", "4.9e-324", "-0.0",
          "123456789", "1e400", "1_000", "inf", "nan", "0x10", "1d0", "#x10", "1/3", "abc", "."]
print(f"# Python {sys.version.split()[0]} csv.QUOTE_NONNUMERIC: field repr-of-float|error")
for f in fields:
    try:
        row = next(csv.reader(io.StringIO(f), quoting=csv.QUOTE_NONNUMERIC))
        print(f, repr(row[0]))
    except ValueError:
        print(f, "error")
