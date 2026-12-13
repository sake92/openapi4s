package demo

import java.io.{InputStream, OutputStream}
import java.net.{StandardProtocolFamily, UnixDomainSocketAddress}
import java.nio.ByteBuffer
import java.nio.channels.{ClosedChannelException, ServerSocketChannel, SocketChannel}
import java.nio.file.{Files, Path}

/** USER CODE, not generated: Unix domain socket streams with only the JDK (16+). */
object UnixSocket {

  final case class Conn(channel: SocketChannel) {
    val in: InputStream = new InputStream {
      override def read(): Int = {
        val b = new Array[Byte](1)
        if read(b, 0, 1) == -1 then -1 else b(0) & 0xff
      }
      override def read(b: Array[Byte], off: Int, len: Int): Int =
        if len == 0 then 0 else channel.read(ByteBuffer.wrap(b, off, len))
      override def close(): Unit = channel.close()
    }
    val out: OutputStream = new OutputStream {
      override def write(b: Int): Unit = write(Array(b.toByte), 0, 1)
      override def write(b: Array[Byte], off: Int, len: Int): Unit = {
        val buf = ByteBuffer.wrap(b, off, len)
        while buf.hasRemaining do channel.write(buf)
      }
      override def close(): Unit = channel.close()
    }
  }

  def connect(path: Path): Conn = {
    val ch = SocketChannel.open(StandardProtocolFamily.UNIX)
    ch.connect(UnixDomainSocketAddress.of(path))
    Conn(ch)
  }

  /** Accepts connections on a virtual thread. Close the returned channel to stop. */
  def serve(path: Path)(onConnect: Conn => Unit): ServerSocketChannel = {
    Files.deleteIfExists(path)
    val server = ServerSocketChannel.open(StandardProtocolFamily.UNIX)
    server.bind(UnixDomainSocketAddress.of(path))
    Thread.ofVirtual().name("unix-accept").start { () =>
      try while true do onConnect(Conn(server.accept()))
      catch { case _: ClosedChannelException => () }
    }
    server
  }
}
