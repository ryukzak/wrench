    .data
value:           .word -5
    .text
    .org     0x100
_start:
    addi t0, zero, value       /                            /                /
    ; CTRL runs last: it sees a0 loaded by MEM in the same bundle
                               /                            / lw a0, 0(t0)   / blt a0, zero, mem_seen
    addi s1, zero, -1          /                            /                / halt
mem_seen:
    ; CTRL sees a2 written by ALU in the same bundle
    addi a2, zero, 7           /                            /                / bnez a2, alu_seen
    addi s1, zero, -2          /                            /                / halt
alu_seen:
    addi ra, zero, 100         /                            /                /
    ; ALU reads the old ra: jal in CTRL overwrites it after
    mv a3, ra                  /                            /                / jal ra, link_seen
link_seen:
    mv a4, ra                  / addi s1, zero, 1           /                / halt
