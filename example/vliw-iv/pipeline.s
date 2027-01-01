    .text
_start:
    addi t0, zero, 24              / addi t1, zero, 2               /  /
    mul t3, t1, t1                 / addi t2, zero, 3               /  /
                                   / div a0, t0, t1                 /  /      ; issue 2, ready 10
                                   / div a1, t0, t2                 /  /      ; issue 3, ready 11
                                   / div a2, t0, t3                 /  /      ; issue 4, ready 12

                                   /                                /  /
                                   /                                /  /
                                   /                                /  /
                                   /                                /  /
                                   /                                /  /

    mv s1, a0                      /                                /  /
    add s1, s1, a1                 /                                /  /
    add s1, s1, a2                 /                                /  / halt
