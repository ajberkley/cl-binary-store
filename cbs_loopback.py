# Upgrade standard input and standard output to binary, loopback data that comes
# in from standard input to standard output using cl-binary-store.
# Call as python -u cbs_loopback.py

import read_cl_binary_store
import write_cl_binary_store
import tcp_instruction

import sys
import os

bin_stdin = os.fdopen(sys.stdin.fileno(), 'rb', buffering=0)
bin_stdout = os.fdopen(sys.stdout.fileno(), 'wb', buffering=0)

while True:
    data = read_cl_binary_store.read_one_object(bin_stdin);
    # print(f"Read '{data}'", file=sys.stderr);
    if isinstance(data, tcp_instruction.tcp_instruction):
        data.execute();
    else:
        # print(f"Writing it back")
        write_cl_binary_store.write_one_object(bin_stdout, data);
