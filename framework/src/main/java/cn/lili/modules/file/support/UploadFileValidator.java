package cn.lili.modules.file.support;

import cn.hutool.core.text.CharSequenceUtil;
import cn.lili.common.enums.ResultCode;
import cn.lili.common.exception.ServiceException;
import org.springframework.web.multipart.MultipartFile;

import java.io.IOException;
import java.io.InputStream;
import java.nio.charset.StandardCharsets;
import java.util.Arrays;
import java.util.Locale;
import java.util.Map;

/**
 * 上传文件类型校验。
 * <p>
 * 只认文件头识别出的真实类型：后缀必须在白名单内且与文件头一致，存储用的扩展名和 Content-Type
 * 一律取服务端识别结果，不信任客户端传入的 MIME。SVG、HTML 等可携带脚本的格式不在白名单内。
 *
 * @author lilishop
 */
public final class UploadFileValidator {

    /** 识别文件头需要读取的字节数 */
    private static final int HEADER_SIZE = 16;

    /** 允许的后缀 -> 该后缀对应的文件头类型 */
    private static final Map<String, FileType> ALLOWED_EXTENSIONS = Map.ofEntries(
            Map.entry("jpg", FileType.JPEG),
            Map.entry("jpeg", FileType.JPEG),
            Map.entry("png", FileType.PNG),
            Map.entry("gif", FileType.GIF),
            Map.entry("webp", FileType.WEBP),
            Map.entry("bmp", FileType.BMP),
            Map.entry("pdf", FileType.PDF),
            Map.entry("mp4", FileType.ISO_MEDIA),
            Map.entry("m4v", FileType.ISO_MEDIA),
            Map.entry("mov", FileType.ISO_MEDIA),
            Map.entry("webm", FileType.WEBM));

    private UploadFileValidator() {
    }

    /**
     * 校验上传文件，返回服务端确定的扩展名和 Content-Type。
     *
     * @param file 上传文件
     * @return 校验通过的文件类型信息
     */
    public static ValidatedFile validate(MultipartFile file) {
        if (file == null || file.isEmpty()) {
            throw new ServiceException(ResultCode.FILE_NOT_EXIST_ERROR);
        }
        String extension = extensionOf(file.getOriginalFilename());
        FileType expected = ALLOWED_EXTENSIONS.get(extension);
        if (expected == null) {
            throw new ServiceException(ResultCode.FILE_TYPE_NOT_SUPPORT);
        }
        FileType actual = detect(readHeader(file));
        if (actual != expected) {
            throw new ServiceException(ResultCode.FILE_TYPE_NOT_SUPPORT);
        }
        String contentType = switch (actual) {
            case ISO_MEDIA -> "mov".equals(extension) ? "video/quicktime" : "video/mp4";
            default -> actual.contentType;
        };
        return new ValidatedFile(extension, contentType);
    }

    private static String extensionOf(String filename) {
        if (CharSequenceUtil.isBlank(filename) || filename.lastIndexOf('.') < 0) {
            return "";
        }
        return filename.substring(filename.lastIndexOf('.') + 1).trim().toLowerCase(Locale.ROOT);
    }

    private static byte[] readHeader(MultipartFile file) {
        try (InputStream input = file.getInputStream()) {
            return input.readNBytes(HEADER_SIZE);
        } catch (IOException e) {
            throw new ServiceException(ResultCode.FILE_TYPE_NOT_SUPPORT);
        }
    }

    static FileType detect(byte[] h) {
        if (startsWith(h, 0, 0xFF, 0xD8, 0xFF)) {
            return FileType.JPEG;
        }
        if (startsWith(h, 0, 0x89, 'P', 'N', 'G', 0x0D, 0x0A, 0x1A, 0x0A)) {
            return FileType.PNG;
        }
        if (ascii(h, 0, "GIF87a") || ascii(h, 0, "GIF89a")) {
            return FileType.GIF;
        }
        if (ascii(h, 0, "RIFF") && ascii(h, 8, "WEBP")) {
            return FileType.WEBP;
        }
        if (ascii(h, 0, "BM")) {
            return FileType.BMP;
        }
        if (ascii(h, 0, "%PDF-")) {
            return FileType.PDF;
        }
        if (ascii(h, 4, "ftyp")) {
            return FileType.ISO_MEDIA;
        }
        if (startsWith(h, 0, 0x1A, 0x45, 0xDF, 0xA3)) {
            return FileType.WEBM;
        }
        return null;
    }

    private static boolean startsWith(byte[] h, int offset, int... expected) {
        if (h.length < offset + expected.length) {
            return false;
        }
        for (int i = 0; i < expected.length; i++) {
            if ((h[offset + i] & 0xFF) != expected[i]) {
                return false;
            }
        }
        return true;
    }

    private static boolean ascii(byte[] h, int offset, String expected) {
        byte[] bytes = expected.getBytes(StandardCharsets.US_ASCII);
        return h.length >= offset + bytes.length
                && Arrays.equals(h, offset, offset + bytes.length, bytes, 0, bytes.length);
    }

    enum FileType {
        JPEG("image/jpeg"),
        PNG("image/png"),
        GIF("image/gif"),
        WEBP("image/webp"),
        BMP("image/bmp"),
        PDF("application/pdf"),
        /** mp4 / m4v / mov 共用 ISO 媒体容器头 */
        ISO_MEDIA("video/mp4"),
        WEBM("video/webm");

        private final String contentType;

        FileType(String contentType) {
            this.contentType = contentType;
        }
    }

    /**
     * 校验通过的文件类型
     *
     * @param extension   小写扩展名，不含点
     * @param contentType 服务端确定的 Content-Type
     */
    public record ValidatedFile(String extension, String contentType) {
    }
}
