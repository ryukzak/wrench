# VLIW-IV Instruction Set Architecture (ISA) Documentation

The VLIW ISA is a simple register-based instruction set inspired by VLIW (Very Long Instruction Word) principles and RISC-V. This documentation provides an overview of the instructions available in the VLIW ISA, their syntax, and their semantics.

## Architecture Overview

The VLIW architecture is a 32-bit VLIW (Very Long Instruction Word) architecture inspired by RISC-V and classic VLIW designs. It features:

- 32 general-purpose registers (including one hardwired zero register — writes to `zero` are silently ignored)
- Fixed-length 14-byte (112-bit) instruction bundles, divided into 4 slots for parallel execution
- Load-store architecture (memory access only through specific instructions in dedicated slots)
- Simple addressing modes
- Memory-mapped I/O
- Support for function calls and returns through jump-and-link instructions
- Arithmetic, logical, and control flow operations executed in parallel where possible
- Static scheduling with one bundle issued per cycle and configurable ALU latencies

This architecture emphasizes instruction-level parallelism (ILP) through wide instructions, making it ideal for educational exploration of VLIW concepts like compiler scheduling, slot utilization, and parallelism trade-offs, while maintaining RISC-like simplicity in individual operations.

Comments in VLIW assembly code are denoted by the `;` character.

Inspired by [RISC-V](https://riscv.org/wp-content/uploads/2017/05/riscv-spec-v2.2.pdf) and classic VLIW designs.

## Immediate Value Relocation Directives

The VLIW assembly language provides special directives for handling larger immediate values that don't fit within the standard instruction formats similar to RISC-IV implementation:

- **%hi(symbol)**
    - **Description:** Extract the upper 20 bits of a 32-bit address or immediate value, rounded up by half a `%lo` field (`+0x800`) to compensate for the sign extension of `%lo`
    - **Usage:** `lui rd, %hi(symbol) / nop / nop / nop`
    - **Operation:** `%hi(symbol) = ((symbol + 0x800) >> 12) & 0xFFFFF`

- **%lo(symbol)**
    - **Description:** Extract the lower 12 bits of a 32-bit address or immediate value, sign-extended from bit 11, so `%lo(0xFFFFFFFF)` is `-1` rather than `0xFFF`
    - **Usage:** `addi rd, rs, %lo(symbol) / nop / nop / nop`
    - **Operation:** `%lo(symbol) = signext(symbol[11:0])`

These directives are typically used together to load a full 32-bit address into a register. The `+0x800` in `%hi` cancels the borrow caused by a negative `%lo`, so the pair reconstructs any 32-bit value exactly:

```assembly
lui  a0, %hi(address)     / nop / nop / nop ; Load upper 20 bits into a0
addi a0, a0, %lo(address) / nop / nop / nop ; Add lower 12 bits to a0
```

## Instructions

Instruction size: 14 bytes (112-bit bundle).

```text
Bundle: [ALU1:32] [ALU2:32] [MEM:24] [CTRL:24]

[ALU1/ALU2]:
  [opcode:5] [rd:5] [rs1:5] [rs2:5] [reserved:12]   ; add sub mul mulh div rem sll srl sra and or xor
  [opcode:5] [rd:5] [rs1:5] [imm_sign:17]           ; addi slti
  [opcode:5] [rd:5] [imm_unsign:20] [reserved:2]    ; lui
  [opcode:5] [rd:5] [rs1:5] [reserved:17]           ; mv
  [opcode:5] [reserved:27]                          ; nop
[MEM] (24 bits):
  [opcode:3] [rd:5]  [base:5] [offset_sign:11]      ; lw lb        (reg = rd)
  [opcode:3] [rs2:5] [base:5] [offset_sign:11]      ; sw sb        (reg = rs2)
  [opcode:3] [reserved:21]                          ; nop
[CTRL] (24 bits):
  [opcode:4] [rs1:5] [rs2:5] [offset_sign:10]       ; beq bne blt bge bltu bgeu
  [opcode:4] [rs1:5] [offset_sign:15]               ; beqz bnez
  [opcode:4] [rd:5]  [offset_sign:15]               ; jal
  [opcode:4] [rd:5]  [rs1:5] [imm_sign:10]          ; jalr
  [opcode:4] [offset_sign:20]                       ; j
  [opcode:4] [reserved:20]                          ; nop halt
```

The two ALU slots are 32 bits each; MEM and CTRL are 24 bits each, for a 112-bit (14-byte)
bundle. The opcode occupies the high bits of its slot, sized to the number of operations the slot
defines: 5 bits for ALU (17 ops), 4 for CTRL (13 ops), 3 for MEM (5 ops). Register fields
follow the opcode; the remaining low bits hold the immediate/offset.

### Instruction Fetch

A bundle is fetched in one read: the instruction bus is as wide as a bundle, so all 14 bytes come at
once. There is no instruction register: each fetch reads memory, even for a bundle fetched before.
`mem:reads` and `profile` count that read on top of the data accesses of the MEM slot, so
a bundle with `lw` costs 2 reads and one with `sw` 1 read and 1 write.

### Operand Fields

Every immediate and offset is narrower than the machine word, because a slot is 24 or 32 bits with
the opcode and register fields already spent. A value outside its field is a translation error:

| Operand                                                   | Width           | Accepted values   |
| --------------------------------------------------------- | --------------- | ----------------- |
| `lw`, `lb`, `sw`, `sb` offset                             | 11-bit signed   | `-1024..1023`     |
| `addi`, `slti` immediate                                  | 17-bit signed   | `-65536..65535`   |
| `beq`, `bne`, `blt`, `bge`, `bltu`, `bgeu` displacement   | 10-bit signed   | `-512..511`       |
| `jalr` immediate                                          | 10-bit signed   | `-512..511`       |
| `beqz`, `bnez`, `jal` displacement                        | 15-bit signed   | `-16384..16383`   |
| `j` displacement                                          | 20-bit signed   | `-524288..524287` |
| `lui` immediate                                           | 20-bit unsigned | `0..1048575`      |

Branches and jumps (`beq`, `bne`, `blt`, `bge`, `bltu`, `bgeu`, `beqz`, `bnez`, `jal`, `j`) are
written with an absolute target address, so a label and a number literal mean the same thing. Only
the machine code is relative: the translator encodes the displacement `k = <address> - pc`, where
`pc` is the address of the bundle, and the processor adds it back (`pc <- pc + k`). The step-by-step
report shows `k`, and a target out of reach is rejected by that distance. `jalr` is not relative:
its immediate is added to a register.

### Execution Model

A bundle has four slots separated by `/`. A blank slot is equivalent to `nop`.

```assembly
;   ALU1           / ALU2             / Memory           / Control
    add t0, a0, a1 / addi t1, a2, 1   / lw t2, 128(zero) / beqz a4, done
    addi t0, t0, 1 /                  /                  /
done:
                   /                  /                  / halt
```

Wrench checks the bundle for scheduling conflicts before running any slot.
ALU1, ALU2 and Memory run in an order drawn from the [seed](README.md#seed).
Control runs last. A single-cycle write is visible to later slots in that order.
In this example, `t3` can use either the old or the new value of `t1`.

```assembly
add t3, t1, t2 / add t1, t0, t1 / /
```

A multi-cycle operation reads its operands when its slot runs and reserves its
destination until writeback. It can reuse its own input as the destination.
Any other instruction that reads or writes a reserved register causes a
scheduling error, even in the issuing bundle and regardless of the seed. This includes
memory addresses, stored values, branch operands and link registers.

#### Multi-cycle ALU operations

Wrench issues one bundle per cycle, starting at cycle 0. An operation with
latency `L` issued in cycle `c` has its result ready for the next consumer
in cycle `c + L`. Set latencies by ALU mnemonic using positive integers.
Unlisted operations, Memory and Control take one cycle.

```yaml
vliw:
  latency:
    mul: 2
```

```assembly
addi t0, zero, 3 / addi t1, zero, 4 / /  ; cycle 0
add t2, t0, t1   / mul t3, t0, t1   / /  ; cycle 1
addi t2, t2, 1   /                  / /  ; cycle 2, ALU2 is busy
add t4, t2, t3   /                  / /  ; cycle 3, t3 is ready
```

- Leave a busy slot blank or use `nop`. The other slots can keep working.
  Wrench reports scheduling conflicts at the offending cycle and PC. It never inserts stalls.
- Writing `zero` occupies the ALU and discards the result.
- `halt` allows writes that finish at the end of its cycle. Later writes cause a scheduling error.
- Slot utilization counts a multi-cycle operation once, when issued.

#### Pipelined division

`latency.div` sets how long one division takes. `initiation_interval.div` sets how
many cycles must pass before the **same ALU** can start another division. It
defaults to the division latency. Each ALU has its own divider.

```yaml
vliw:
  latency:
    div: 3
  initiation_interval:
    div: 1
```

```assembly
addi t0, zero, 24 / addi t1, zero, 3 / /
addi t2, zero, 2  / div a0, t0, t1   / /       ; cycle 1, ready at 4
                  / div a1, t0, t2   / /       ; cycle 2, ready at 5
                  /                  / /       ; cycle 3, both in flight
mv s1, a0         /                  / /       ; cycle 4, s1 = 8
add s1, s1, a1    /                  / / halt  ; cycle 5, s1 = 20
```

At cycle 3, `{vliw:pending}` shows `a0:1, a1:2`. The numbers count the cycles
left until each register can be used. Only `div` can overlap on one ALU.
Other operations on that ALU must wait for the last division to finish.

Try the [three-division example](../example/vliw-iv/pipeline.s) with its
[configuration](../example/vliw-iv/pipeline.yaml). Set `initiation_interval.div`
to 2 to see the second division rejected.

```sh
wrench --isa vliw-iv example/vliw-iv/pipeline.s -c example/vliw-iv/pipeline.yaml
```

### Slot 0 and Slot 1: ALU Operations (Identical)

- **Load Upper Immediate**
    - **Syntax:** `lui <rd>, <k>`
    - **Description:** Load a 20-bit immediate value shifted left by 12 bits into the destination register.
    - **Operation:** `rd <- k << 12`

- **Move**
    - **Syntax:** `mv <rd>, <rs>`
    - **Description:** Move the value from the source register to the destination register.
    - **Operation:** `rd <- rs`

- **Add Immediate**
    - **Syntax:** `addi <rd>, <rs1>, <k>`
    - **Description:** Add a 17-bit signed immediate value to the source register and store the result in the destination register.
    - **Operation:** `rd <- rs1 + k`

- **Add**
    - **Syntax:** `add <rd>, <rs1>, <rs2>`
    - **Description:** Add the values of two source registers and store the result in the destination register.
    - **Operation:** `rd <- rs1 + rs2`

- **Subtract**
    - **Syntax:** `sub <rd>, <rs1>, <rs2>`
    - **Description:** Subtract the value of the second source register from the first source register and store the result in the destination register.
    - **Operation:** `rd <- rs1 - rs2`

- **Multiply**
    - **Syntax:** `mul <rd>, <rs1>, <rs2>`
    - **Description:** Multiply the values of two source registers and store the result in the destination register.
    - **Operation:** `rd <- rs1 * rs2`

- **Multiply High**
    - **Syntax:** `mulh <rd>, <rs1>, <rs2>`
    - **Description:** Multiply the values of two source registers and store the high part of the result in the destination register.
    - **Operation:** `rd <- (rs1 * rs2) >> (word size)`

- **Divide**
    - **Syntax:** `div <rd>, <rs1>, <rs2>`
    - **Description:** Divide the value of the first source register by the value of the second source register and store the result in the destination register. The quotient is rounded toward zero, as in RISC-V: `-7 / 2 = -3`. Division by zero gives `-1`, `-2^31 / -1` gives `-2^31`.
    - **Operation:** `rd <- rs1 / rs2`

- **Remainder**
    - **Syntax:** `rem <rd>, <rs1>, <rs2>`
    - **Description:** Compute the remainder of the division of the first source register by the second source register and store the result in the destination register. The remainder has the sign of the dividend: `-7 % 2 = -1`. Remainder by zero gives `rs1`, `-2^31 % -1` gives `0`.
    - **Operation:** `rd <- rs1 % rs2`

- **Logical Shift Left**
    - **Syntax:** `sll <rd>, <rs1>, <rs2>`
    - **Description:** Shift the value of the first source register left by the number of bits specified in the lower 5 bits of the second source register and store the result in the destination register.
    - **Operation:** `rd <- rs1 << (rs2 & 0x1F)`

- **Logical Shift Right**
    - **Syntax:** `srl <rd>, <rs1>, <rs2>`
    - **Description:** Shift the value of the first source register right (zero-fill) by the number of bits specified in the lower 5 bits of the second source register and store the result in the destination register.
    - **Operation:** `rd <- rs1 >>> (rs2 & 0x1F)`

- **Arithmetic Shift Right**
    - **Syntax:** `sra <rd>, <rs1>, <rs2>`
    - **Description:** Shift the value of the first source register right by the number of bits specified in the lower 5 bits of the second source register, preserving the sign, and store the result in the destination register.
    - **Operation:** `rd <- rs1 >> (rs2 & 0x1F)`

- **Bitwise AND**
    - **Syntax:** `and <rd>, <rs1>, <rs2>`
    - **Description:** Perform a bitwise AND on the values of two source registers and store the result in the destination register.
    - **Operation:** `rd <- rs1 & rs2`

- **Bitwise OR**
    - **Syntax:** `or <rd>, <rs1>, <rs2>`
    - **Description:** Perform a bitwise OR on the values of two source registers and store the result in the destination register.
    - **Operation:** `rd <- rs1 | rs2`

- **Bitwise XOR**
    - **Syntax:** `xor <rd>, <rs1>, <rs2>`
    - **Description:** Perform a bitwise XOR on the values of two source registers and store the result in the destination register.
    - **Operation:** `rd <- rs1 ^ rs2`

- **Set Less Than Immediate**
    - **Syntax:** `slti <rd>, <rs1>, <k>`
    - **Description:** Set the destination register to 1 if the source register is less than the immediate (signed), else 0.
    - **Operation:** `rd <- (rs1 < k) ? 1 : 0`

- **NOP**
    - **Syntax:** `nop`, or leave the slot blank (just whitespace)
    - **Description:** No operation.

### Slot 2: Memory Operations

- **Load Word**
    - **Syntax:** `lw <rd>, <offset>(<rs1>)`
    - **Description:** Load a word from memory at the address computed by adding the offset to the base register into the destination register.
    - **Operation:** `rd <- M[offset + rs1]`

- **Load Byte**
    - **Syntax:** `lb <rd>, <offset>(<rs1>)`
    - **Description:** Load a byte from memory at the address computed by adding the offset to the base register, sign-extend it to 32 bits, and store in the destination register.
    - **Operation:** `rd <- signext(M[offset + rs1][7:0])`

- **Store Word**
    - **Syntax:** `sw <rs2>, <offset>(<rs1>)`
    - **Description:** Store the value from the source register into memory at the address computed by adding the offset to the base register.
    - **Operation:** `M[offset + rs1] <- rs2`

- **Store Byte**
    - **Syntax:** `sb <rs2>, <offset>(<rs1>)`
    - **Description:** Store the lower 8 bits of the value from the source register into memory at the address computed by adding the offset to the base register.
    - **Operation:** `M[offset + rs1] <- rs2 & 0xFF`

- **NOP**
    - **Syntax:** `nop`, or leave the slot blank (just whitespace)
    - **Description:** No operation.

### Slot 3: Control Operations

- **Jump**
    - **Syntax:** `j <address>`
    - **Description:** Jump to the address. Encoded as the displacement `k = <address> - pc`.
    - **Operation:** `pc <- pc + k`

- **Jump and Link**
    - **Syntax:** `jal <rd>, <address>`
    - **Description:** Store the address of the next instruction in the destination register and jump to the address. Encoded as the displacement `k = <address> - pc`.
    - **Operation:** `rd <- pc + 14, pc <- pc + k`  // Adjusted for bundle size

- **Jump and Link Register**
    - **Syntax:** `jalr <rd>, <rs1>, <k>`
    - **Description:** Store the address of the next instruction in the destination register and jump to the address computed by adding the immediate value to the value in the source register.
    - **Operation:** `rd <- pc + 14, pc <- rs1 + k`  // Adjusted for bundle size

- **Branch if Equal to Zero**
    - **Syntax:** `beqz <rs1>, <address>`
    - **Description:** Jump to the address if the value in the source register is zero. Encoded as the displacement `k = <address> - pc`.
    - **Operation:** `if rs1 == 0 then pc <- pc + k`

- **Branch if Not Equal to Zero**
    - **Syntax:** `bnez <rs1>, <address>`
    - **Description:** Jump to the address if the value in the source register is not zero. Encoded as the displacement `k = <address> - pc`.
    - **Operation:** `if rs1 != 0 then pc <- pc + k`

- **Branch if Less Than**
    - **Syntax:** `blt <rs1>, <rs2>, <address>`
    - **Description:** Jump to the address if the value in the first source register is less than the value in the second source register. Encoded as the displacement `k = <address> - pc`.
    - **Operation:** `if rs1 < rs2 then pc <- pc + k`

- **Branch if Greater Than or Equal**
    - **Syntax:** `bge <rs1>, <rs2>, <address>`
    - **Description:** Jump to the address if the value in the first source register is greater than or equal to the value in the second source register. Encoded as the displacement `k = <address> - pc`.
    - **Operation:** `if rs1 >= rs2 then pc <- pc + k`

- **Branch if Less Than (Unsigned)**
    - **Syntax:** `bltu <rs1>, <rs2>, <address>`
    - **Description:** Jump to the address if the unsigned interpretation of the first source register is less than the unsigned interpretation of the second source register. Encoded as the displacement `k = <address> - pc`.
    - **Operation:** `if unsigned(rs1) < unsigned(rs2) then pc <- pc + k`

- **Branch if Greater Than or Equal (Unsigned)**
    - **Syntax:** `bgeu <rs1>, <rs2>, <address>`
    - **Description:** Jump to the address if the unsigned interpretation of the first source register is greater than or equal to the unsigned interpretation of the second source register. Encoded as the displacement `k = <address> - pc`.
    - **Operation:** `if unsigned(rs1) >= unsigned(rs2) then pc <- pc + k`

- **Branch if Equal**
    - **Syntax:** `beq <rs1>, <rs2>, <address>`
    - **Description:** Jump to the address if the value in the first source register is equal to the value in the second source register. Encoded as the displacement `k = <address> - pc`.
    - **Operation:** `if rs1 == rs2 then pc <- pc + k`

- **Branch if Not Equal**
    - **Syntax:** `bne <rs1>, <rs2>, <address>`
    - **Description:** Jump to the address if the value in the first source register is not equal to the value in the second source register. Encoded as the displacement `k = <address> - pc`.
    - **Operation:** `if rs1 != rs2 then pc <- pc + k`

- **NOP**
    - **Syntax:** `nop`, or leave the slot blank (just whitespace)
    - **Description:** No operation.

- **Halt**
    - **Syntax:** `halt`
    - **Description:** Halt the machine.

## ISA Specific State Views

See [vliw-iv report views](report-views.md#vliw-iv).

### Slot utilization (parallelism)

Each VLIW bundle has four execution slots (memory, ALU1, ALU2, control). A slot containing the corresponding `nop` (or left blank) is idle; everything else counts as active. The simulator tallies how many slots each executed bundle used and exposes three summary view variables. They're typically used with `slice: last` because the values are run-totals.

- `vliw:load-percent` -- average slot utilization across the run, as an integer percent. `(active_slots * 100) / (bundles * 4)`. `25%` means each bundle used one slot on average; `100%` means every slot of every bundle was active.
- `vliw:avg-load` -- average number of active processing units (slots) per executed bundle, rendered with two decimals. `active_slots / bundles`, a value in `0.00`–`4.00`. This is the same measure as `vliw:load-percent` expressed as units-per-bundle instead of a percent of the four-wide width.
- `vliw:bundles-by-load` -- histogram rendered as comma-separated `K:N (P%)` entries, one per non-empty bucket. `K` is the active-slot count, `N` is the number of bundles in that bucket, `P` is its percent share of all executed bundles. Empty buckets are skipped. A peak at 1 means a serial program; a peak at 3-4 means the compiler / programmer is exploiting the pipeline.

Example -- print a load summary at the end of the simulation:

```yaml
reports:
    - name: vliw-load
      slice: last
      view: |
        vliw:load-percent:    {vliw:load-percent}
        vliw:avg-load:        {vliw:avg-load}
        vliw:bundles-by-load: {vliw:bundles-by-load}
```

For `hello.s` running on this ISA the summary reads:

```text
vliw:load-percent:    81%
vliw:avg-load:        3.24
vliw:bundles-by-load: 1:3 (9%), 3:16 (48%), 4:14 (42%)
```

— 14 fully-packed bundles (`4:14 (42%)`), 16 three-wide (`3:16 (48%)`), 3 with a single active slot (`1:3 (9%)`), no idle or two-slot bundles, for an average of `3.24` active units per bundle.

All three lines are also emitted together by the generic `{isa-specific}` summary block, which lets a single report template stay uniform across ISAs.
