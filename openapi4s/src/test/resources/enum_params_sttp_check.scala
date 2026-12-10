import enumparams.clients.OrdersClient
import enumparams.models.*

object EnumParamsCheck {
  def main(args: Array[String]): Unit = {
    val req = new OrdersClient("http://localhost").listOrders(
      OrderStatus.`in-progress`,
      "a",
      Some(Region.`eu-west`),
      Region.us,
      Some(Region.`eu-west`),
      Some(5)
    )
    val uri = req.uri.toString
    assert(uri == "http://localhost/orders/in-progress/a?region=eu-west", uri)
    assert(req.header("X-Region").contains("us"), req.headers)
    assert(req.header("X-Opt-Region").contains("eu-west"), req.headers)
    assert(req.header("X-Limit").contains("5"), req.headers)
  }
}
