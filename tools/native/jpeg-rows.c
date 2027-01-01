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

#if !defined(_WIN32)
#include <unistd.h>
#include <fcntl.h>

struct jpeg_writer {
    struct jpeg_error_mgr error;
    struct jpeg_compress_struct jpeg;
    jmp_buf failed;
    FILE *file;
    unsigned char *row;
};

static void write_failure(j_common_ptr jpeg) {
    struct jpeg_writer *writer = (struct jpeg_writer *)jpeg->client_data;
    longjmp(writer->failed, 1);
}

static int writer_close(struct jpeg_writer *writer) {
    jpeg_destroy_compress(&writer->jpeg);
    free(writer->row);
    int failed = writer->file != NULL && fclose(writer->file) != 0;
    free(writer);
    return failed ? 0 : 1;
}

/* The caller owns an opaque BGRA raster, and keeps its own descriptor.
 * libjpeg writes to a duplicate descriptor; only one row and the codec's
 * destination buffer are needed. No compressed image is retained. */
int habu_jpeg_write_bgra(const unsigned char *pixels, size_t size,
        int width, int height, int stride, int quality, int fd) {
    if (width <= 0 || height <= 0 || width > JPEG_MAX_DIMENSION ||
            height > JPEG_MAX_DIMENSION || stride < 0 ||
            (size_t)stride < (size_t)width * 4 ||
            (size_t)stride > size / (size_t)height ||
            quality < 1 || quality > 100) return 0;
    struct jpeg_writer *volatile writer = calloc(1, sizeof(*writer));
    if (writer == NULL) return 0;
    int duplicate = fcntl(fd, F_DUPFD_CLOEXEC, 0);
    if (duplicate < 0) { free(writer); return 0; }
    writer->file = fdopen(duplicate, "wb");
    if (writer->file == NULL) { close(duplicate); free(writer); return 0; }
    writer->jpeg.err = jpeg_std_error(&writer->error);
    writer->jpeg.client_data = writer;
    writer->error.error_exit = write_failure;
    if (setjmp(writer->failed)) { writer_close(writer); return 0; }
    jpeg_create_compress(&writer->jpeg);
    jpeg_stdio_dest(&writer->jpeg, writer->file);
    writer->jpeg.image_width = (JDIMENSION)width;
    writer->jpeg.image_height = (JDIMENSION)height;
#ifdef JCS_EXTENSIONS
    writer->jpeg.input_components = 4;
    writer->jpeg.in_color_space = JCS_EXT_BGRA;
#else
    writer->jpeg.input_components = 3;
    writer->jpeg.in_color_space = JCS_RGB;
    writer->row = malloc((size_t)width * 3);
    if (writer->row == NULL) { writer_close(writer); return 0; }
#endif
    jpeg_set_defaults(&writer->jpeg);
    jpeg_set_quality(&writer->jpeg, quality, TRUE);
    jpeg_start_compress(&writer->jpeg, TRUE);
    while (writer->jpeg.next_scanline < writer->jpeg.image_height) {
        const unsigned char *source = pixels + (size_t)writer->jpeg.next_scanline * stride;
#ifdef JCS_EXTENSIONS
        JSAMPROW row = (JSAMPROW)source;
#else
        for (int x = 0; x < width; ++x) {
            writer->row[x * 3] = source[x * 4 + 2];
            writer->row[x * 3 + 1] = source[x * 4 + 1];
            writer->row[x * 3 + 2] = source[x * 4];
        }
        JSAMPROW row = writer->row;
#endif
        if (jpeg_write_scanlines(&writer->jpeg, &row, 1) != 1) {
            writer_close(writer);
            return 0;
        }
    }
    jpeg_finish_compress(&writer->jpeg);
    return writer_close(writer);
}
#endif /* native descriptor encoder currently qualified on POSIX only */
