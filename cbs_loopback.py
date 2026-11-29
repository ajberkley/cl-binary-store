# Upgrade standard input and standard output to binary, loopback data that comes
# in from standard input to standard output using cl-binary-store.
# Call as python -u cbs_loopback.py

import read_cl_binary_store
import write_cl_binary_store

import sys
import os
import time

bin_stdin = os.fdopen(sys.stdin.fileno(), 'rb', buffering=0)
bin_stdout = os.fdopen(sys.stdout.fileno(), 'wb', buffering=0)

timer_start = 0
timer_end = 0

def timer_start():
    global timer_start;
    timer_start = time.time_ns();
def timer_stop():
    global timer_end;
    timer_end = time.time_ns();
def timer_report():
    global timer_end, timer_start;
    if timer_start != 0:
        if timer_end == 0:
            timer_stop();
        print(f"Took {(timer_end - timer_start)/1000.0} microseconds", file=sys.stderr);
        
def shutdown():
    timer_report();
    sys.exit(0);

class TCP_INSTRUCTION:
    def __init__(self, SIGNAL=None):
        self.signal = SIGNAL;
    def execute():
        match self.signal:
            case 0: timer_start();
            case 1: timer_end();
            case 2: shutdown();

while True:
    print(f"Waiting...", file=sys.stderr);
    data = read_cl_binary_store.read_one_object(bin_stdin);
    print(f"Read '{data}'", file=sys.stderr);
    if isinstance(data,TCP_INSTRUCTION):
        data.execute();
    else:
        print(f"Writing it back")
        write_cl_binary_store.write_one_object(bin_stdout, data);
    time.sleep(1)



