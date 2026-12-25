import java.awt.*; import java.awt.geom.*; import java.awt.image.*; import java.io.*; import java.nio.*; import java.util.*; import javax.imageio.*;
/** Draws the icon: java native/Icon.java. A flat violet tile with a puzzle piece. Writes resources/icon.png, native/icon.icns (on Mac) and native/icon.ico. */
public class Icon {
  static BufferedImage draw(int n) {
    var image = new BufferedImage(n, n, BufferedImage.TYPE_INT_ARGB); var g = image.createGraphics();
    g.setRenderingHint(RenderingHints.KEY_ANTIALIASING, RenderingHints.VALUE_ANTIALIAS_ON); g.scale(n / 1024.0, n / 1024.0);
    g.setColor(new Color(0x7158D9)); g.fill(new RoundRectangle2D.Double(100, 100, 824, 824, 370, 370));
    var piece = new Area(new RoundRectangle2D.Double(300, 390, 350, 350, 60, 60));
    piece.add(new Area(new Ellipse2D.Double(400, 268, 150, 150))); piece.add(new Area(new Ellipse2D.Double(622, 490, 150, 150)));
    piece.subtract(new Area(new Ellipse2D.Double(268, 495, 140, 140))); piece.subtract(new Area(new Ellipse2D.Double(405, 632, 140, 140)));
    g.setColor(Color.WHITE); g.fill(piece); g.dispose(); return image;
  }
  static byte[] png(int n) throws IOException { var out = new ByteArrayOutputStream(); ImageIO.write(draw(n), "png", out); return out.toByteArray(); }
  public static void main(String[] a) throws Exception {
    ImageIO.write(draw(256), "png", new File("resources/icon.png"));
    int[] sizes = {16, 32, 48, 64, 128, 256}; var data = new ArrayList<byte[]>(); for (int s : sizes) data.add(png(s));
    var head = ByteBuffer.allocate(6 + 16 * sizes.length).order(ByteOrder.LITTLE_ENDIAN); head.putShort((short) 0).putShort((short) 1).putShort((short) sizes.length);
    int at = head.capacity(); for (int i = 0; i < sizes.length; i++) { byte s = (byte) (sizes[i] == 256 ? 0 : sizes[i]); head.put(s).put(s).put((byte) 0).put((byte) 0).putShort((short) 1).putShort((short) 32).putInt(data.get(i).length).putInt(at); at += data.get(i).length; }
    try (var out = new FileOutputStream("native/icon.ico")) { out.write(head.array()); for (var d : data) out.write(d); }
    String[] types = {"icp4", "icp5", "ic07", "ic08", "ic09", "ic10", "ic11", "ic12", "ic13", "ic14"}; int[] px = {16, 32, 128, 256, 512, 1024, 32, 64, 256, 512};
    var body = new ByteArrayOutputStream(); var o = new DataOutputStream(body); for (int i = 0; i < types.length; i++) { var d = png(px[i]); o.writeBytes(types[i]); o.writeInt(d.length + 8); o.write(d); }
    try (var out = new DataOutputStream(new FileOutputStream("native/icon.icns"))) { out.writeBytes("icns"); out.writeInt(body.size() + 8); body.writeTo(out); }
  }
}
