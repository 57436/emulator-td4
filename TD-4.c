#include <assert.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <errno.h>
#include <ctype.h>

typedef struct {
    uint8_t a, b, in, out, carry;
    uint8_t pc, rom[16];
    uint16_t warned_opcode_mask;
    uint8_t  warned_invalid_imm;
} td4_t;

/* ==========================================================================
 *  Имена опкодов
 * ========================================================================== */
static const char *opcode_name(uint8_t alu) {
    static const char *name[] = {
        "ADD A,Im", "MOV A,B ", "IN A    ", "MOV A,Im",
        "MOV B,A ", "MOV B,Im", "ADD B,Im", "IN B    ",
        "OUT B?  ", "OUT B   ", "OUT Im  ", "???     ",
        "JZ B?   ", "JZ B?   ", "JC Im   ", "JMP Im  ",
    };
    return name[alu & 0xF];
}

/* ==========================================================================
 *  Классификация опкода
 * ========================================================================== */
static int td4_classify_opcode(uint8_t alu, uint8_t imm) {
    switch (alu) {
    case 0x0: case 0x3: case 0x6: case 0x5:
    case 0xA: case 0xE: case 0xF:
        return 0;
    case 0x1: case 0x2: case 0x4: case 0x7: case 0x9:
        return (imm == 0) ? 0 : 1;
    case 0x8:
    case 0xC:
    case 0xD:
        return 1;
    case 0xB:
    default:
        return 2;
    }
}

/* ==========================================================================
 *  Ядро процессора
 * ========================================================================== */
static int td4_step(td4_t *t, FILE *in, FILE *out) {
    assert(t);
    const uint8_t ins = t->rom[t->pc & 0xF];
    const uint8_t alu = (ins >> 4) & 0xF;
    const uint8_t imm = (ins >> 0) & 0xF;
    uint8_t next = t->pc + 1;

    int cls = td4_classify_opcode(alu, imm);
    if (cls == 1) {
        if (!(t->warned_opcode_mask & (1u << alu))) {
            fprintf(stderr,
                "\n[!] ПРЕДУПРЕЖДЕНИЕ: недокументированный опкод 0x%X (%s) "
                "с imm=0x%X на PC=%X.\n"
                "    Программа может работать некорректно!\n"
                "    (байт: %c%c%c%c %c%c%c%c)\n\n",
                alu, opcode_name(alu), imm, t->pc,
                (ins>>7)&1?'1':'0', (ins>>6)&1?'1':'0',
                (ins>>5)&1?'1':'0', (ins>>4)&1?'1':'0',
                (ins>>3)&1?'1':'0', (ins>>2)&1?'1':'0',
                (ins>>1)&1?'1':'0', ins&1?'1':'0');
            t->warned_opcode_mask |= (uint16_t)(1u << alu);
        }
    } else if (cls == 2) {
        if (!(t->warned_opcode_mask & (1u << alu))) {
            fprintf(stderr,
                "\n[!!] ПРЕДУПРЕЖДЕНИЕ: недопустимый опкод 0x%X "
                "с imm=0x%X на PC=%X.\n"
                "    Программа почти наверняка будет работать некорректно!\n"
                "    (байт: %c%c%c%c %c%c%c%c)\n"
                "    Инструкция будет проигнорирована (NOP).\n\n",
                alu, imm, t->pc,
                (ins>>7)&1?'1':'0', (ins>>6)&1?'1':'0',
                (ins>>5)&1?'1':'0', (ins>>4)&1?'1':'0',
                (ins>>3)&1?'1':'0', (ins>>2)&1?'1':'0',
                (ins>>1)&1?'1':'0', ins&1?'1':'0');
            t->warned_opcode_mask |= (uint16_t)(1u << alu);
        }
    }

    if (in) {
        if (alu == 2 || alu == 7) {
            unsigned d = 0;
            if (out) {
                if (fprintf(out, "IN: ") < 0) return -1;
            }
            if (fscanf(in, "%x", &d) != 1) return -1;
            t->in = d & 0xF;
        }
    }

    switch (alu) {
    case 0x0: t->a += imm; t->carry = !!(t->a & 0xF0); break;
    case 0x1: t->a = t->b; break;
    case 0x2: t->a = t->in; break;
    case 0x3: t->a = imm; break;
    case 0x4: t->b = t->a; break;
    case 0x5: t->b = imm; break;
    case 0x6: t->b += imm; t->carry = !!(t->b & 0xF0); break;
    case 0x7: t->b = t->in; break;
    case 0x8: t->out = t->b; break;
    case 0x9: t->out = t->b; break;
    case 0xA: t->out = imm; break;
    case 0xB: break;
    case 0xC:
    case 0xD:
        next = (t->b == 0) ? (t->b & 0xF) : next;
        break;
    case 0xE: next = t->carry ? imm : next; break;
    case 0xF: next = imm; break;
    }
    t->a &= 0xF;
    t->b &= 0xF;

    if (out) {
        if (fprintf(out,
            "PC:%X %s IM:%X A:%X B:%X OUT:%X CARRY:%X\n",
            t->pc, opcode_name(alu), imm, t->a, t->b, t->out, t->carry) < 0) return -1;
    }
    t->pc = next & 0xF;
    return 0;
}

/* ==========================================================================
 *  Ассемблер
 * ========================================================================== */
static void lowerify(char *s, size_t len) {
    for (size_t i = 0; i < len; i++) {
        const int ch = s[i];
        if (ch >= 'A' && ch <= 'Z')
            s[i] = ch ^ 32;
    }
}

static int td4_asm(td4_t *t, FILE *in, FILE *err) {
    assert(t); assert(in); assert(err);
    int s = 0, line = 1;
    memset(t, 0, sizeof (*t));
    for (s = 0; s < 17; line++) {
        char buf[256] = { 0, }, op[8] = { 0,}, arg1[8] = { 0, }, arg2[8] = { 0, };
        int args = 0;
        lowerify(op, sizeof (op));
        lowerify(arg1, sizeof(arg1));
        lowerify(arg2, sizeof(arg2));
        if (!fgets(buf, sizeof(buf), in)) break;
        for (size_t i = 0; i < sizeof(buf); i++) {
            const int ch = buf[i];
            if (ch == ';' || ch == '#') buf[i] = '\0';
        }
        args = sscanf(buf, "%7s %7s %7s", op, arg1, arg2);
        if (args <= 0) {
            continue;
        } else if (!strcmp(op, "add")) {
            if (args != 3) { return -1; }
            if (!strcmp(arg1, "a")) {
                t->rom[s++ % 16] = (0x0 << 4) | (atoi(arg2) & 0xF);
            } else if (!strcmp(arg1, "b")) {
                t->rom[s++ % 16] = (0x6 << 4) | (atoi(arg2) & 0xF);
            } else {
                fprintf(stderr, "invalid operands to add on line %d\n", line);
                return -1;
            }
        } else if (!strcmp(op, "mov")) {
            if (args != 3) { return -1; }
            if (!strcmp(arg1, "a")) {
                if (!strcmp(arg2, "b")) {
                    t->rom[s++ % 16] = (0x1 << 4);
                } else {
                    t->rom[s++ % 16] = (0x3 << 4) | (atoi(arg2) & 0xF);
                }
            } if (!strcmp(arg1, "b")) {
                if (!strcmp(arg2, "a")) {
                    t->rom[s++ % 16] = (0x4 << 4);
                } else {
                    t->rom[s++ % 16] = (0x5 << 4) | (atoi(arg2) & 0xF);
                }
            } else {
                fprintf(stderr, "invalid operands to mov on line %d\n", line);
                return -1;
            }
        } else if (!strcmp(op, "in")) {
            if (args != 2) { return -1; }
            if (!strcmp(arg1, "a")) {
                t->rom[s++ % 16] = (0x2 << 4);
            } else if (!strcmp(arg1, "b")) {
                t->rom[s++ % 16] = (0x7 << 4);
            } else {
                return -1;
            }
        } else if (!strcmp(op, "out")) {
            if (args != 2) { return -1; }
            if (!strcmp(arg1, "a")) {
                fprintf(stderr, "'a' is not a valid operand for 'out' on line %d\n", line);
                return -1;
            } else if (!strcmp(arg1, "b")) {
                t->rom[s++ % 16] = (0x9 << 4);
            } else {
                t->rom[s++ % 16] = (0xA << 4) | (atoi(arg1) & 0xF);
            }
        } else if (!strcmp(op, "jc")) {
            if (args != 2) { return -1; }
            t->rom[s++ % 16] = (0xE << 4) | (atoi(arg1) & 0xF);
        } else if (!strcmp(op, "jmp")) {
            if (args != 2) { return -1; }
            t->rom[s++ % 16] = (0xF << 4) | (atoi(arg1) & 0xF);
        } else {
            fprintf(err, "invalid operation on line %d: '%s'\n", line, buf);
            return -1;
        }
        if (s > 16) {
            fprintf(err, "too many instructions (>16) on line %d\n", line);
            return -1;
        }
    }
    return 0;
}

/* ==========================================================================
 *  fopen_or_die
 * ========================================================================== */
static FILE *fopen_or_die(const char *file, const char *mode) {
    assert(file); assert(mode);
    const int e = errno;
    errno = 0;
    FILE *f = fopen(file, mode);
    if (!f) {
        fprintf(stderr, "Unable to open '%s' in mode '%s': %s\n", file, mode, strerror(errno));
        exit(1);
    }
    errno = e;
    return f;
}

/* ==========================================================================
 *  Сброс состояния процессора (ROM сохраняется)
 * ========================================================================== */
static void td4_reset_state(td4_t *t) {
    assert(t);
    t->pc = 0; t->a = 0; t->b = 0; t->in = 0; t->out = 0; t->carry = 0;
    t->warned_opcode_mask = 0;
    t->warned_invalid_imm = 0;
}

/* ==========================================================================
 *  Загрузка .hex (текстовый формат)
 * ========================================================================== */
static int td4_load_hex_file(td4_t *t, const char *filename) {
    assert(t); assert(filename);

    FILE *f = fopen(filename, "r");
    if (!f) {
        fprintf(stderr, "Cannot open hex file '%s': %s\n", filename, strerror(errno));
        return -1;
    }

    memset(t->rom, 0, sizeof(t->rom));
    td4_reset_state(t);

    int index = 0;
    int ch;
    char token[8];
    int tlen = 0;
    int in_comment_line = 0;

    while ((ch = fgetc(f)) != EOF) {
        if (ch == '#') { in_comment_line = 1; continue; }
        if (ch == '/' && !in_comment_line) {
            int c2 = fgetc(f);
            if (c2 == '/') { in_comment_line = 1; continue; }
            else ungetc(c2, f);
        }
        if (in_comment_line) {
            if (ch == '\n') in_comment_line = 0;
            continue;
        }
        if (isspace((unsigned char)ch) || ch == ',' || ch == ';') {
            if (tlen > 0) {
                token[tlen] = '\0';
                if (tlen > 2) {
                    fprintf(stderr, "Hex token too long: '%s'\n", token);
                    fclose(f); return -1;
                }
                char *end = NULL;
                long v = strtol(token, &end, 16);
                if (!end || *end) {
                    fprintf(stderr, "Invalid hex token: '%s'\n", token);
                    fclose(f); return -1;
                }
                if (index >= 16) {
                    fprintf(stderr, "Too many bytes in hex file (max 16)\n");
                    fclose(f); return -1;
                }
                t->rom[index++] = (uint8_t)(v & 0xFF);
                tlen = 0;
            }
            continue;
        }
        if (tlen == 1 && token[0] == '0' && (ch == 'x' || ch == 'X')) {
            tlen = 0; continue;
        }
        if (isxdigit((unsigned char)ch)) {
            if (tlen < (int)sizeof(token) - 1) token[tlen++] = (char)ch;
        } else {
            fprintf(stderr, "Unexpected character '%c' in hex file\n", ch);
            fclose(f); return -1;
        }
    }
    if (tlen > 0) {
        token[tlen] = '\0';
        char *end = NULL;
        long v = strtol(token, &end, 16);
        if (!end || *end || index >= 16) {
            fprintf(stderr, "Invalid final token: '%s'\n", token);
            fclose(f); return -1;
        }
        t->rom[index++] = (uint8_t)(v & 0xFF);
    }
    fclose(f);
    if (index != 16) {
        fprintf(stderr, "Warning: hex file contains %d bytes (expected 16). Rest padded with 0.\n", index);
    }
    return 0;
}

/* ==========================================================================
 *  Загрузка .bin (сырой бинарный формат, ровно 16 байт)
 * ========================================================================== */
static int td4_load_bin_file(td4_t *t, const char *filename) {
    assert(t); assert(filename);

    FILE *f = fopen(filename, "rb");
    if (!f) {
        fprintf(stderr, "Cannot open binary file '%s': %s\n", filename, strerror(errno));
        return -1;
    }

    memset(t->rom, 0, sizeof(t->rom));
    td4_reset_state(t);

    size_t got = fread(t->rom, 1, 16, f);
    if (ferror(f)) {
        fprintf(stderr, "Read error in '%s'\n", filename);
        fclose(f);
        return -1;
    }

    if (got < 16) {
        fprintf(stderr, "Warning: binary file contains %zu bytes (expected 16). "
                        "Rest padded with 0.\n", got);
    } else {
        int extra = fgetc(f);
        if (extra != EOF) {
            long remaining = 1;
            while (fgetc(f) != EOF) remaining++;
            fprintf(stderr, "Warning: binary file is longer than 16 bytes; "
                            "only first 16 used (skipped %ld extra).\n", remaining);
        }
    }

    fclose(f);
    return 0;
}

/* ==========================================================================
 *  НОВОЕ: загрузка .txt с автоопределением содержимого
 *
 *  Поддерживает в одном файле:
 *    - комментарии: #, ;, //
 *    - бинарные команды: 8 символов 0/1 (пробелы внутри допустимы)
 *    - hex-команды: 1-2 hex-символа (с/без 0x, с разделителями)
 *    - ассемблерные мнемоники: MOV A, 5  /  ADD B, 3  /  OUT 8  /  JMP 0  /  JC F
 *
 *  Строки можно смешивать в любом порядке.
 * ========================================================================== */

/* Пропустить пробелы в начале строки */
static const char *skip_ws(const char *p) {
    while (*p && isspace((unsigned char)*p)) p++;
    return p;
}

/* Убрать завершающие пробелы/переводы строк на месте */
static void trim_eol(char *s) {
    size_t n = strlen(s);
    while (n > 0 && (s[n-1] == '\n' || s[n-1] == '\r' ||
                     s[n-1] == ' '  || s[n-1] == '\t')) {
        s[--n] = '\0';
    }
}

/* Проверить, что строка — это только 8 символов 0/1 (пробелы игнорируются).
 * Возвращает 1 и записывает байт в *out, иначе 0. */
static int parse_bin_line(const char *line, uint8_t *out) {
    char clean[16];
    int n = 0;
    for (const char *p = line; *p; p++) {
        if (*p == ' ' || *p == '\t' || *p == '\r' || *p == '\n') continue;
        if (*p == '0' || *p == '1') {
            if (n >= 8) return 0;
            clean[n++] = *p;
        } else {
            return 0;
        }
    }
    if (n != 8) return 0;
    uint8_t v = 0;
    for (int i = 0; i < 8; i++) v = (uint8_t)((v << 1) | (clean[i] - '0'));
    *out = v;
    return 1;
}

/* Проверить, что строка — одна hex-команда (1-2 hex-символа).
 * Разделители — пробелы, запятые, ;, 0x-префикс.
 * Возвращает 1 и записывает байт в *out, иначе 0. */
static int parse_hex_line(const char *line, uint8_t *out) {
    /* Собираем hex-символы, пропуская разделители и 0x */
    char token[8];
    int tlen = 0;
    const char *p = line;
    while (*p && isspace((unsigned char)*p)) p++;
    /* 0x-префикс */
    if (p[0] == '0' && (p[1] == 'x' || p[1] == 'X')) p += 2;

    while (*p) {
        char c = *p;
        if (c == ' ' || c == '\t' || c == '\r' || c == '\n') break;
        if (c == ',' || c == ';') break;
        if (!isxdigit((unsigned char)c)) return 0;
        if (tlen >= (int)sizeof(token) - 1) return 0;
        token[tlen++] = c;
        p++;
    }
    if (tlen == 0 || tlen > 2) return 0;
    token[tlen] = '\0';
    char *end = NULL;
    long v = strtol(token, &end, 16);
    if (!end || *end) return 0;
    *out = (uint8_t)(v & 0xFF);
    return 1;
}

/* Разбор одной ассемблерной строки. Записывает байт в *out.
 * Возвращает 1 при успехе, 0 если строка не ассемблерная, -1 при ошибке. */
static int parse_asm_line(const char *line, uint8_t *out, int line_no) {
    char buf[256];
    strncpy(buf, line, sizeof(buf) - 1);
    buf[sizeof(buf) - 1] = '\0';

    /* Убираем комментарии */
    for (size_t i = 0; i < sizeof(buf); i++) {
        if (buf[i] == '#' || buf[i] == ';') { buf[i] = '\0'; break; }
        if (buf[i] == '/' && buf[i+1] == '/') { buf[i] = '\0'; break; }
    }

    char op[16] = {0}, a1[16] = {0}, a2[16] = {0};
    lowerify(op, sizeof(op));
    lowerify(a1, sizeof(a1));
    lowerify(a2, sizeof(a2));

    int args = sscanf(buf, "%15s %15s %15s", op, a1, a2);
    if (args <= 0) return 0;  /* пустая строка */

    /* Нормализуем: убираем запятую в конце a1, если есть */
    size_t l1 = strlen(a1);
    if (l1 > 0 && a1[l1-1] == ',') a1[l1-1] = '\0';

    if (!strcmp(op, "add")) {
        if (args < 3) return -1;
        if (!strcmp(a1, "a")) { *out = (0x0 << 4) | (atoi(a2) & 0xF); return 1; }
        if (!strcmp(a1, "b")) { *out = (0x6 << 4) | (atoi(a2) & 0xF); return 1; }
        return -1;
    }
    if (!strcmp(op, "mov")) {
        if (args < 3) return -1;
        if (!strcmp(a1, "a")) {
            if (!strcmp(a2, "b")) { *out = (0x1 << 4); return 1; }
            *out = (0x3 << 4) | (atoi(a2) & 0xF); return 1;
        }
        if (!strcmp(a1, "b")) {
            if (!strcmp(a2, "a")) { *out = (0x4 << 4); return 1; }
            *out = (0x5 << 4) | (atoi(a2) & 0xF); return 1;
        }
        return -1;
    }
    if (!strcmp(op, "in")) {
        if (args < 2) return -1;
        if (!strcmp(a1, "a")) { *out = (0x2 << 4); return 1; }
        if (!strcmp(a1, "b")) { *out = (0x7 << 4); return 1; }
        return -1;
    }
    if (!strcmp(op, "out")) {
        if (args < 2) return -1;
        if (!strcmp(a1, "b")) { *out = (0x9 << 4); return 1; }
        if (!strcmp(a1, "a")) return -1;  /* out a — запрещено */
        *out = (0xA << 4) | (atoi(a1) & 0xF); return 1;
    }
    if (!strcmp(op, "jc")) {
        if (args < 2) return -1;
        *out = (0xE << 4) | (atoi(a1) & 0xF); return 1;
    }
    if (!strcmp(op, "jmp")) {
        if (args < 2) return -1;
        *out = (0xF << 4) | (atoi(a1) & 0xF); return 1;
    }
    (void)line_no;
    return 0;  /* неизвестная мнемоника — не ассемблерная строка */
}

static int td4_load_txt_file(td4_t *t, const char *filename) {
    assert(t); assert(filename);

    FILE *f = fopen(filename, "r");
    if (!f) {
        fprintf(stderr, "Cannot open txt file '%s': %s\n", filename, strerror(errno));
        return -1;
    }

    memset(t->rom, 0, sizeof(t->rom));
    td4_reset_state(t);

    char line[512];
    int index = 0;
    int line_no = 0;
    int parsed_as_bin = 0, parsed_as_hex = 0, parsed_as_asm = 0;

    while (fgets(line, sizeof(line), f)) {
        line_no++;
        char orig[512];
        strncpy(orig, line, sizeof(orig) - 1);
        orig[sizeof(orig) - 1] = '\0';
        trim_eol(orig);

        /* Пустая строка после обрезки */
        const char *p = skip_ws(orig);
        if (*p == '\0') continue;

        /* Полнострочный комментарий */
        if (*p == '#' || *p == ';') continue;
        if (p[0] == '/' && p[1] == '/') continue;

        if (index >= 16) {
            fprintf(stderr, "Error: too many instructions in '%s' "
                            "(> 16, начиная со строки %d)\n", filename, line_no);
            fclose(f);
            return -1;
        }

        uint8_t byte = 0;

        /* 1) Бинарная команда */
        if (parse_bin_line(orig, &byte)) {
            t->rom[index++] = byte;
            parsed_as_bin++;
            continue;
        }

        /* 2) Hex-команда */
        if (parse_hex_line(orig, &byte)) {
            t->rom[index++] = byte;
            parsed_as_hex++;
            continue;
        }

        /* 3) Ассемблерная мнемоника */
        int r = parse_asm_line(orig, &byte, line_no);
        if (r == 1) {
            t->rom[index++] = byte;
            parsed_as_asm++;
            continue;
        }
        if (r == -1) {
            fprintf(stderr, "Error in '%s', строка %d: не удалось разобрать: '%s'\n",
                    filename, line_no, orig);
            fclose(f);
            return -1;
        }

        fprintf(stderr, "Error in '%s', строка %d: неизвестный формат: '%s'\n",
                filename, line_no, orig);
        fclose(f);
        return -1;
    }

    fclose(f);

    printf("Разобрано: %d бинарных, %d hex, %d ассемблерных (всего %d)\n",
           parsed_as_bin, parsed_as_hex, parsed_as_asm, index);

    if (index == 0) {
        fprintf(stderr, "Warning: в '%s' не найдено ни одной команды.\n", filename);
    } else if (index < 16) {
        fprintf(stderr, "Warning: в '%s' только %d команд (ожидалось до 16). "
                        "Остальное — нули.\n", filename, index);
    }
    return 0;
}

/* ==========================================================================
 *  Автоопределение формата по содержимому файла
 *  Возвращает: 1 — hex (текстовый), 0 — bin (сырой), 2 — txt (смешанный), -1 — ошибка
 * ========================================================================== */
static int td4_detect_format(const char *filename) {
    assert(filename);
    FILE *f = fopen(filename, "rb");
    if (!f) return -1;

    unsigned char buf[1024];
    size_t n = fread(buf, 1, sizeof(buf), f);
    fclose(f);

    if (n == 0) return 0;

    /* Если в первых байтах есть непечатные / не-ASCII — это bin */
    for (size_t i = 0; i < n; i++) {
        unsigned char c = buf[i];
        if (c >= 0x80) return 0;
        if (c == 0) return 0;
        if (!(isprint(c) || isspace(c))) return 0;
    }

    /* Проверяем, есть ли признаки .txt: строки с буквами (мнемоники)
     * или строки с пробелами и 0/1 */
    int has_letters = 0;
    int has_only_hex_and_space = 1;
    int has_only_bin_chars = 1;

    for (size_t i = 0; i < n; i++) {
        unsigned char c = buf[i];
        if (isalpha(c) && c != 'x' && c != 'X') has_letters = 1;
        if (!(isxdigit(c) || isspace(c) || c == ',' || c == ';' ||
              c == '/' || c == '#' || c == 'x' || c == 'X')) {
            has_only_hex_and_space = 0;
        }
        if (c != '0' && c != '1' && !isspace(c)) has_only_bin_chars = 0;
    }

    /* Если есть буквы, не относящиеся к hex — это txt (ассемблер) */
    if (has_letters) return 2;

    /* Если только 0/1 и пробелы — тоже txt */
    if (has_only_bin_chars) return 2;

    /* Если только hex и разделители — это hex */
    if (has_only_hex_and_space) return 1;

    /* Иначе — bin */
    (void)has_only_hex_and_space;
    return 0;
}

/* ==========================================================================
 *  Загрузка файла с автоопределением формата
 * ========================================================================== */
static int td4_load_file_auto(td4_t *t, const char *filename) {
    assert(t); assert(filename);
    int fmt = td4_detect_format(filename);
    if (fmt == 1) {
        if (td4_load_hex_file(t, filename) == 0) {
            printf("Формат определён: hex (текстовый).\n");
            return 0;
        }
        return -1;
    } else if (fmt == 2) {
        if (td4_load_txt_file(t, filename) == 0) {
            printf("Формат определён: txt (смешанный/ассемблер).\n");
            return 0;
        }
        return -1;
    } else if (fmt == 0) {
        if (td4_load_bin_file(t, filename) == 0) {
            printf("Формат определён: bin (сырой бинарный).\n");
            return 0;
        }
        return -1;
    }
    fprintf(stderr, "Cannot open '%s'\n", filename);
    return -1;
}

/* ==========================================================================
 *  Вывод состояния и ROM
 * ========================================================================== */
static void td4_print_state(const td4_t *t) {
    assert(t);
    const uint8_t ins = t->rom[t->pc & 0xF];
    const uint8_t alu = (ins >> 4) & 0xF;
    const uint8_t imm = ins & 0xF;

    printf("+----------------------------------------------------------+\n");
    printf("|                    TD-4 STATE                            |\n");
    printf("+----------------------------------------------------------+\n");
    printf("| PC = %X (%c%c%c%c)   A = %X (%c%c%c%c)   B = %X (%c%c%c%c)              |\n",
        t->pc,
        (t->pc>>3)&1?'1':'0', (t->pc>>2)&1?'1':'0', (t->pc>>1)&1?'1':'0', t->pc&1?'1':'0',
        t->a,
        (t->a>>3)&1?'1':'0', (t->a>>2)&1?'1':'0', (t->a>>1)&1?'1':'0', t->a&1?'1':'0',
        t->b,
        (t->b>>3)&1?'1':'0', (t->b>>2)&1?'1':'0', (t->b>>1)&1?'1':'0', t->b&1?'1':'0');
    printf("| OUT= %X (%c%c%c%c)  IN = %X (%c%c%c%c)  CARRY = %d                  |\n",
        t->out,
        (t->out>>3)&1?'1':'0', (t->out>>2)&1?'1':'0', (t->out>>1)&1?'1':'0', t->out&1?'1':'0',
        t->in,
        (t->in>>3)&1?'1':'0', (t->in>>2)&1?'1':'0', (t->in>>1)&1?'1':'0', t->in&1?'1':'0',
        t->carry);
    printf("| NEXT: %s  IM=%X  (bin: %c%c%c%c %c%c%c%c)                   |\n",
        opcode_name(alu), imm,
        (ins>>7)&1?'1':'0', (ins>>6)&1?'1':'0', (ins>>5)&1?'1':'0', (ins>>4)&1?'1':'0',
        (ins>>3)&1?'1':'0', (ins>>2)&1?'1':'0', (ins>>1)&1?'1':'0', ins&1?'1':'0');
    printf("+----------------------------------------------------------+\n");
}

static void td4_print_rom(const td4_t *t) {
    assert(t);
    printf("ROM:\n");
    for (int i = 0; i < 16; i++) {
        const uint8_t ins = t->rom[i];
        const uint8_t alu = (ins >> 4) & 0xF;
        int cls = td4_classify_opcode(alu, ins & 0xF);
        const char *mark = (cls == 0) ? "  " : (cls == 1 ? "? " : "!!");
        printf("  %s%s[%X] 0x%02X  %c%c%c%c %c%c%c%c  %s %X\n",
            (i == t->pc) ? "->" : "  ",
            mark,
            i, ins,
            (ins>>7)&1?'1':'0', (ins>>6)&1?'1':'0', (ins>>5)&1?'1':'0', (ins>>4)&1?'1':'0',
            (ins>>3)&1?'1':'0', (ins>>2)&1?'1':'0', (ins>>1)&1?'1':'0', ins&1?'1':'0',
            opcode_name(alu), ins & 0xF);
    }
    printf("  Легенда: '? ' — недокументированный, '!!' — недопустимый\n");
}

/* ==========================================================================
 *  Запуск программы (с пошаговым режимом)
 * ========================================================================== */
static int td4_run_program(td4_t *t, int steps, int step_mode) {
    assert(t);
    if (steps <= 0) steps = 16;
    if (steps > 100000) {
        printf("Слишком много шагов, ограничиваю до 100000.\n");
        steps = 100000;
    }

    for (int i = 0; i < steps; i++) {
        if (td4_step(t, NULL, NULL) < 0) break;
        td4_print_state(t);

        if (step_mode && i + 1 < steps) {
            printf("--- шаг %d из %d, Enter для продолжения, 'q'+Enter для остановки ---\n",
                   i + 1, steps);
            fflush(stdout);
            char line[32];
            if (!fgets(line, sizeof(line), stdin)) return -1;
            if (line[0] == 'q' || line[0] == 'Q') {
                printf("Пошаговый прогон прерван пользователем.\n");
                return -1;
            }
        }
    }
    return 0;
}

/* ==========================================================================
 *  Ручной ввод
 * ========================================================================== */
static int td4_parse_binary(const char *line, uint8_t *out_byte) {
    assert(line); assert(out_byte);
    char clean[16];
    int n = 0;
    for (const char *p = line; *p; p++) {
        if (*p == ' ' || *p == '\t' || *p == '\r' || *p == '\n') continue;
        if (*p == '0' || *p == '1') {
            if (n >= 8) return 0;
            clean[n++] = *p;
        } else {
            return 0;
        }
    }
    if (n != 8) return 0;
    uint8_t v = 0;
    for (int i = 0; i < 8; i++) v = (uint8_t)((v << 1) | (clean[i] - '0'));
    *out_byte = v;
    return 1;
}

static int td4_check_opcode(uint8_t ins) {
    uint8_t alu = (ins >> 4) & 0xF;
    uint8_t imm = ins & 0xF;
    int cls = td4_classify_opcode(alu, imm);
    return (cls == 0) ? 1 : (cls == 1 ? 0 : -1);
}

/* Общий обработчик команд. */
static int td4_handle_common_cmd(td4_t *t, const char *cmd, const char *arg) {
    if (!strcmp(cmd, "quit") || !strcmp(cmd, "q")) return 2;
    if (!strcmp(cmd, "menu") || !strcmp(cmd, "m"))  return 1;
    if (!strcmp(cmd, "state")) td4_print_state(t);
    else if (!strcmp(cmd, "rom")) td4_print_rom(t);
    else if (!strcmp(cmd, "reset")) {
        td4_reset_state(t);
        printf("CPU сброшен (ROM сохранён).\n");
        td4_print_state(t);
    } else if (!strcmp(cmd, "pc")) {
        char *end = NULL;
        long v = strtol(arg, &end, 16);
        if (end && !*end && v >= 0 && v <= 15) {
            t->pc = (uint8_t)v;
            td4_print_state(t);
        } else printf("Ошибка: PC должен быть 0..F\n");
    } else if (!strcmp(cmd, "run")) {
        int n = 16;
        int step_mode = 0;
        char a1[32] = {0}, a2[32] = {0};
        sscanf(arg, "%31s %31s", a1, a2);
        if (a1[0]) {
            if (!strcmp(a1, "step")) {
                step_mode = 1;
            } else {
                n = atoi(a1);
                if (n <= 0) n = 16;
                if (!strcmp(a2, "step")) step_mode = 1;
            }
        }
        td4_run_program(t, n, step_mode);
    } else if (!strcmp(cmd, "step")) {
        int n = 1;
        if (arg[0]) n = atoi(arg);
        if (n <= 0) n = 1;
        td4_run_program(t, n, 1);
    } else if (!strcmp(cmd, "load")) {
        if (arg[0] && td4_load_file_auto(t, arg) == 0) {
            printf("ROM загружен из '%s'.\n", arg);
            td4_print_rom(t); td4_print_state(t);
        } else if (!arg[0]) {
            printf("Ошибка: укажите имя файла\n");
        }
    } else if (!strcmp(cmd, "help") || !strcmp(cmd, "h")) {
        printf("Команды:\n");
        printf("  :run [N] [step]   — выполнить N шагов (по умолч. 16); step — с паузами\n");
        printf("  :step [N]         — N шагов с паузами (по умолч. 1)\n");
        printf("  :state            — состояние\n");
        printf("  :rom              — ROM\n");
        printf("  :pc <0-F>         — установить PC\n");
        printf("  :reset            — сброс CPU (ROM сохраняется)\n");
        printf("  :load <файл>      — загрузить ROM (авто hex/bin/txt)\n");
        printf("  :menu / :m        — вернуться в главное меню\n");
        printf("  :quit / :q        — выход из программы\n");
    } else {
        printf("Неизвестная команда: %s\n", cmd);
    }
    return 0;
}

static void td4_manual_mode(td4_t *t) {
    assert(t);
    char line[256];
    printf("\n=== РЕЖИМ РУЧНОГО ВВОДА ===\n");
    printf("Вводите 8-битные команды (например 00110011).\n");
    printf("Недокументированные/недопустимые команды вызывают предупреждение,\n");
    printf("но выполнение продолжается.\n");
    printf("Введите :help для списка команд.\n\n");

    while (1) {
        printf("td4> ");
        fflush(stdout);
        if (!fgets(line, sizeof(line), stdin)) return;

        if (line[0] == ':') {
            char cmd[32] = {0}, arg[128] = {0};
            sscanf(line + 1, "%31s %127[^\n]", cmd, arg);
            int r = td4_handle_common_cmd(t, cmd, arg);
            if (r == 1) { printf("Возврат в меню.\n"); return; }
            if (r == 2) { printf("Выход.\n"); exit(0); }
            continue;
        }

        uint8_t ins = 0;
        if (!td4_parse_binary(line, &ins)) {
            printf("Ошибка: команда должна содержать ровно 8 бит (0/1).\n");
            continue;
        }

        int chk = td4_check_opcode(ins);
        if (chk < 0) {
            printf("[!!] Недопустимая команда — программа может работать некорректно!\n");
        } else if (chk == 0) {
            printf("[!] Недокументированная команда — возможны отклонения от железа.\n");
        }

        t->rom[t->pc & 0xF] = ins;
        td4_step(t, NULL, NULL);
        td4_print_state(t);
    }
}

/* ==========================================================================
 *  Меню
 * ========================================================================== */
static int td4_interactive_menu_once(td4_t *t) {
    assert(t);
    printf("|=====================================================|\n");
    printf("|                TD-4 VIRTUAL EMULATOR                |\n");
    printf("|=====================================================|\n");
    printf("|  1 — загрузить .hex файл (текстовый, hex)           |\n");
    printf("|  2 — загрузить .bin файл (бинарный)                 |\n");
    printf("|  3 — загрузить .txt файл (hex/bin/asm вперемешку)   |\n");
    printf("|  4 — ручной ввод (8 бит)                            |\n");
    printf("|  5 — ассемблер (.asm)                               |\n");
    printf("|  0 — выход                                          |\n");
    printf("|=====================================================|\n");
    printf("|  Выбор:==>"); fflush(stdout);

    char line[256];
    if (!fgets(line, sizeof(line), stdin)) return 0;
    int choice = atoi(line);

    if (choice >= 1 && choice <= 3) {
        const char *kind = (choice == 1) ? ".hex" :
                           (choice == 2) ? ".bin" : ".txt";
        printf("Имя %s файла: ", kind); fflush(stdout);
        if (!fgets(line, sizeof(line), stdin)) return 0;
        size_t len = strlen(line);
        while (len > 0 && (line[len-1] == '\n' || line[len-1] == '\r')) line[--len] = '\0';
        if (!len) { printf("Имя не задано.\n"); return 1; }

        int ok;
        if (choice == 1) {
            ok = (td4_load_hex_file(t, line) == 0);
        } else if (choice == 2) {
            ok = (td4_load_bin_file(t, line) == 0);
        } else {
            ok = (td4_load_txt_file(t, line) == 0);
        }
        if (!ok) {
            fprintf(stderr, "Не удалось загрузить '%s'.\n", line);
            return 1;
        }
        printf("ROM загружен из '%s'.\n", line);
        td4_print_rom(t);
        td4_print_state(t);
        printf("\nКоманды: :run [N] [step]  :step [N]  :state  :rom  :reset  :load  :menu  :quit\n\n");
        char cmdline[256];
        while (1) {
            printf("td4> "); fflush(stdout);
            if (!fgets(cmdline, sizeof(cmdline), stdin)) return 0;
            if (cmdline[0] != ':') {
                printf("В этом режиме команды начинаются с ':'. Введите :help.\n");
                continue;
            }
            char cmd[32] = {0}, arg[256] = {0};
            sscanf(cmdline + 1, "%31s %255[^\n]", cmd, arg);
            int r = td4_handle_common_cmd(t, cmd, arg);
            if (r == 1) { printf("Возврат в меню.\n"); break; }
            if (r == 2) { printf("Выход.\n"); return 0; }
        }
    } else if (choice == 4) {
        td4_manual_mode(t);
    } else if (choice == 5) {
        printf("Имя .asm файла: "); fflush(stdout);
        if (!fgets(line, sizeof(line), stdin)) return 0;
        size_t len = strlen(line);
        while (len > 0 && (line[len-1] == '\n' || line[len-1] == '\r')) line[--len] = '\0';
        if (!len) { printf("Имя не задано.\n"); return 1; }
        FILE *in = fopen(line, "rb");
        if (!in) { fprintf(stderr, "Cannot open '%s'\n", line); return 1; }
        if (td4_asm(t, in, stderr) < 0) {
            fclose(in); fprintf(stderr, "Ошибка ассемблирования.\n"); return 1;
        }
        fclose(in);
        printf("Ассемблирование успешно.\n");
        td4_print_rom(t);
        td4_print_state(t);
        printf("\nПереход в режим выполнения.\n");
        printf("Команды: :run [N] [step]  :step [N]  :state  :rom  :reset  :load  :menu  :quit\n\n");
        char cmdline[256];
        while (1) {
            printf("td4> "); fflush(stdout);
            if (!fgets(cmdline, sizeof(cmdline), stdin)) return 0;
            if (cmdline[0] != ':') {
                printf("В этом режиме команды начинаются с ':'. Введите :help.\n");
                continue;
            }
            char cmd[32] = {0}, arg[256] = {0};
            sscanf(cmdline + 1, "%31s %255[^\n]", cmd, arg);
            int r = td4_handle_common_cmd(t, cmd, arg);
            if (r == 1) { printf("Возврат в меню.\n"); break; }
            if (r == 2) { printf("Выход.\n"); return 0; }
        }
    } else {
        printf("Выход.\n");
        return 0;
    }
    return 1;
}

static void td4_interactive_menu(td4_t *t) {
    assert(t);
    while (td4_interactive_menu_once(t)) {
        printf("\n");
    }
}

/* ==========================================================================
 *  main
 * ========================================================================== */
int main(int argc, char **argv) {
    td4_t td4 = { .pc = 0, }, *t = &td4;

    if (argc < 2) {
        td4_interactive_menu(t);
        return 0;
    }
    if (argc < 3) {
        fprintf(stderr, "Usage: %s hex|bin|txt|asm|dump|auto FILE #steps?\n", argv[0]);
        fprintf(stderr, "       %s             (интерактивное меню)\n", argv[0]);
        fprintf(stderr, "\nРежимы:\n");
        fprintf(stderr, "  hex  FILE  — ROM из текстового hex-файла (через запятую)\n");
        fprintf(stderr, "  bin  FILE  — ROM из сырого бинарного файла (ровно 16 байт)\n");
        fprintf(stderr, "  txt  FILE  — ROM из .txt (hex/bin/asm вперемешку)\n");
        fprintf(stderr, "  asm  FILE  — ассемблировать .asm\n");
        fprintf(stderr, "  dump FILE  — ассемблировать .asm и вывести hex-дамп\n");
        fprintf(stderr, "  auto FILE  — автоопределение формата\n");
        return 1;
    }

    const char *mode = argv[1];
    const char *fname = argv[2];

    if (!strcmp(mode, "hex")) {
        FILE *in = fopen_or_die(fname, "rb");
        for (size_t i = 0; i < 16; i++) {
            unsigned d = 0;
            if (fscanf(in, "%x,", &d) != 1) break;
            t->rom[i] = (uint8_t)d;
        }
        fclose(in);
    } else if (!strcmp(mode, "bin")) {
        if (td4_load_bin_file(t, fname) != 0) return 1;
    } else if (!strcmp(mode, "txt")) {
        if (td4_load_txt_file(t, fname) != 0) return 1;
    } else if (!strcmp(mode, "auto")) {
        if (td4_load_file_auto(t, fname) != 0) return 1;
    } else if (!strcmp(mode, "asm") || !strcmp(mode, "dump")) {
        FILE *in = fopen_or_die(fname, "rb");
        if (td4_asm(t, in, stderr) < 0) { (void)fclose(in); return 1; }
        fclose(in);
        if (!strcmp(mode, "dump")) {
            for (size_t i = 0; i < 16; i++)
                if (fprintf(stdout, "0x%X,\n", t->rom[i]) < 0) return -1;
            return 0;
        }
    } else {
        fprintf(stderr, "not implemented '%s'\n", mode);
        return 1;
    }

    const int steps = argc > 3 ? atoi(argv[3]) : 0;
    if (steps < 0) return 1;
    for (int s = 0; !steps || s < steps; s++)
        if (td4_step(t, stdin, stdout) < 0) break;
    return 0;
}
