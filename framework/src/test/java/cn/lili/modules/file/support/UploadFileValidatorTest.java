package cn.lili.modules.file.support;

import cn.lili.common.exception.ServiceException;
import cn.lili.common.utils.Base64DecodeMultipartFile;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.mock.web.MockMultipartFile;

import java.nio.charset.StandardCharsets;
import java.util.Base64;

import static org.assertj.core.api.Assertions.assertThat;
import static org.assertj.core.api.Assertions.assertThatThrownBy;

class UploadFileValidatorTest {

    private static final byte[] PNG = {(byte) 0x89, 'P', 'N', 'G', 0x0D, 0x0A, 0x1A, 0x0A, 0, 0, 0, 0x0D, 'I', 'H', 'D', 'R'};
    private static final byte[] JPEG = {(byte) 0xFF, (byte) 0xD8, (byte) 0xFF, (byte) 0xE0, 0, 0x10, 'J', 'F', 'I', 'F', 0};
    private static final byte[] MP4 = {0, 0, 0, 0x18, 'f', 't', 'y', 'p', 'i', 's', 'o', 'm', 0, 0, 2, 0};
    private static final byte[] HTML = "<html><script>alert(1)</script></html>".getBytes(StandardCharsets.UTF_8);

    @Test
    @DisplayName("后缀与文件头一致时通过，Content-Type 取服务端识别结果而不是客户端传值")
    void acceptsMatchingImageAndIgnoresClientContentType() {
        MockMultipartFile file = new MockMultipartFile("file", "a.PNG", "text/html", PNG);

        UploadFileValidator.ValidatedFile result = UploadFileValidator.validate(file);

        assertThat(result.extension()).isEqualTo("png");
        assertThat(result.contentType()).isEqualTo("image/png");
    }

    @Test
    @DisplayName("jpg、mp4、mov 正常通过")
    void acceptsJpegAndVideo() {
        assertThat(UploadFileValidator.validate(new MockMultipartFile("file", "a.jpeg", "image/jpeg", JPEG)).contentType())
                .isEqualTo("image/jpeg");
        assertThat(UploadFileValidator.validate(new MockMultipartFile("file", "a.mp4", "video/mp4", MP4)).contentType())
                .isEqualTo("video/mp4");
        assertThat(UploadFileValidator.validate(new MockMultipartFile("file", "a.mov", "video/quicktime", MP4)).contentType())
                .isEqualTo("video/quicktime");
    }

    @Test
    @DisplayName("Content-Type 伪装成图片的 HTML 文件被拒绝")
    void rejectsHtmlDisguisedAsImage() {
        MockMultipartFile file = new MockMultipartFile("file", "a.png", "image/png", HTML);

        assertThatThrownBy(() -> UploadFileValidator.validate(file)).isInstanceOf(ServiceException.class);
    }

    @Test
    @DisplayName("白名单外的后缀即使文件头是图片也被拒绝")
    void rejectsDangerousExtension() {
        assertThatThrownBy(() -> UploadFileValidator.validate(new MockMultipartFile("file", "a.html", "image/png", PNG)))
                .isInstanceOf(ServiceException.class);
        assertThatThrownBy(() -> UploadFileValidator.validate(new MockMultipartFile("file", "a.svg", "image/svg+xml", PNG)))
                .isInstanceOf(ServiceException.class);
        assertThatThrownBy(() -> UploadFileValidator.validate(new MockMultipartFile("file", "noext", "image/png", PNG)))
                .isInstanceOf(ServiceException.class);
    }

    @Test
    @DisplayName("后缀和文件头类型不一致被拒绝")
    void rejectsExtensionMismatch() {
        assertThatThrownBy(() -> UploadFileValidator.validate(new MockMultipartFile("file", "a.pdf", "application/pdf", PNG)))
                .isInstanceOf(ServiceException.class);
    }

    @Test
    @DisplayName("base64 声明为图片但内容是 HTML 时被拒绝")
    void rejectsBase64Html() {
        String base64 = "data:image/png;base64," + Base64.getEncoder().encodeToString(HTML);

        assertThatThrownBy(() -> UploadFileValidator.validate(Base64DecodeMultipartFile.base64Convert(base64)))
                .isInstanceOf(ServiceException.class);
    }

    @Test
    @DisplayName("base64 图片正常通过")
    void acceptsBase64Png() {
        String base64 = "data:image/png;base64," + Base64.getEncoder().encodeToString(PNG);

        assertThat(UploadFileValidator.validate(Base64DecodeMultipartFile.base64Convert(base64)).extension()).isEqualTo("png");
    }

    @Test
    @DisplayName("空文件被拒绝")
    void rejectsEmptyFile() {
        assertThatThrownBy(() -> UploadFileValidator.validate(null)).isInstanceOf(ServiceException.class);
        assertThatThrownBy(() -> UploadFileValidator.validate(new MockMultipartFile("file", "a.png", "image/png", new byte[0])))
                .isInstanceOf(ServiceException.class);
    }
}
