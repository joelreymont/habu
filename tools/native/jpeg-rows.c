/* Keep libjpeg's nonreturning error_exit inside a C stack frame. The caller
 * lends compressed bytes until close, owns the output row, and decides every
 * PDF/image policy. No complete decoded image or global state is retained. */
#include <stddef.h>
#include <stdio.h>
#include <stdlib.h>
#include <stdint.h>
#include <limits.h>
#include <setjmp.h>
#include <jpeglib.h>

struct jpeg_rows {
    struct jpeg_error_mgr error;
    struct jpeg_decompress_struct jpeg;
    jmp_buf failed;
};

static void failure(j_common_ptr jpeg) {
    struct jpeg_rows *rows = (struct jpeg_rows *)jpeg->client_data;
    longjmp(rows->failed, 1);
}

static void message(j_common_ptr jpeg, int level) {
    /* libjpeg can otherwise manufacture a partial image after truncated data. */
    if (level < 0) failure(jpeg);
}

void habu_jpeg_rows_close(struct jpeg_rows *rows) {
    if (rows == NULL) return;
    jpeg_destroy_decompress(&rows->jpeg);
    free(rows);
}

struct jpeg_rows *habu_jpeg_rows_open(const unsigned char *bytes,
        size_t size, int channels, int transform) {
    if (size > ULONG_MAX || (channels == 1 && transform == 1)) return NULL;
    struct jpeg_rows *volatile rows = calloc(1, sizeof(*rows));
    if (rows == NULL) return NULL;
    rows->jpeg.err = jpeg_std_error(&rows->error);
    rows->jpeg.client_data = rows;
    rows->error.error_exit = failure;
    rows->error.emit_message = message;
    if (setjmp(rows->failed)) {
        habu_jpeg_rows_close(rows);
        return NULL;
    }
    jpeg_create_decompress(&rows->jpeg);
    jpeg_mem_src(&rows->jpeg, bytes, size);
    if (jpeg_read_header(&rows->jpeg, TRUE) != JPEG_HEADER_OK ||
            jpeg_has_multiple_scans(&rows->jpeg) ||
            rows->jpeg.num_components != channels ||
            (channels != 1 && channels != 3) ||
            transform < -1 || transform > 1) {
        habu_jpeg_rows_close(rows);
        return NULL;
    }
    if (channels == 3 && transform >= 0)
        rows->jpeg.jpeg_color_space = transform ? JCS_YCbCr : JCS_RGB;
    rows->jpeg.out_color_space = channels == 3 ? JCS_RGB : JCS_GRAYSCALE;
    if (!jpeg_start_decompress(&rows->jpeg) ||
            rows->jpeg.output_components != channels) {
        habu_jpeg_rows_close(rows);
        return NULL;
    }
    return rows;
}

unsigned int habu_jpeg_rows_width(const struct jpeg_rows *rows) {
    return rows->jpeg.output_width;
}

unsigned int habu_jpeg_rows_height(const struct jpeg_rows *rows) {
    return rows->jpeg.output_height;
}

/* 1: one row written, 0: at end, -1: decoder rejected the input. */
int habu_jpeg_rows_read(struct jpeg_rows *rows, unsigned char *row,
        size_t capacity) {
    if ((size_t)rows->jpeg.output_width * rows->jpeg.output_components >
            capacity) return -1;
    if (rows->jpeg.output_scanline == rows->jpeg.output_height) return 0;
    if (setjmp(rows->failed)) return -1;
    return jpeg_read_scanlines(&rows->jpeg, &row, 1) == 1 ? 1 : -1;
}

int habu_jpeg_rows_finish(struct jpeg_rows *rows) {
    if (rows->jpeg.output_scanline != rows->jpeg.output_height) return 0;
    if (setjmp(rows->failed)) return 0;
    return jpeg_finish_decompress(&rows->jpeg) ? 1 : 0;
}
