import enumparams.clients.OrdersClient
import enumparams.models.*

object EnumParamsCheck {
  def main(args: Array[String]): Unit = {
    val client = new OrdersClient("http://localhost")
    val req = client.listOrders(
      OrderStatus.`in-progress`,
      "a",
      xRegion = Region.us,
      region = Some(Region.`eu-west`),
      tag = Seq("x", "y"),
      xOptRegion = Some(Region.`eu-west`),
      xLimit = Some(5)
    )
    val uri = req.uri.toString
    assert(uri == "http://localhost/orders/in-progress/a?region=eu-west&tag=x&tag=y", uri)
    assert(req.header("X-Region").contains("us"), req.headers)
    assert(req.header("X-Opt-Region").contains("eu-west"), req.headers)
    assert(req.header("X-Limit").contains("5"), req.headers)
    // optional params can be left out: no empty `tag=` and no `limit`, the server applies its default
    val minimal = client.listOrders(OrderStatus.`in-progress`, "a", Region.us)
    assert(minimal.uri.toString == "http://localhost/orders/in-progress/a", minimal.uri.toString)
    assert(minimal.header("X-Opt-Region").isEmpty, minimal.headers)
  }
}
