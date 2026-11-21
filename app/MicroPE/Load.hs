module MicroPE.Load where

import MicroPE.Load.Prelude
import MicroPE.Runtime.Machine
import MicroPE.Runtime.Program
import MicroPE.Heap

load :: Options -> IO (Program, Machine)
load opts = undefined