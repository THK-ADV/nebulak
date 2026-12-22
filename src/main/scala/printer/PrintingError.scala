package printer

case class PrintingError(expected: String, found: String) extends Throwable {

  override def fillInStackTrace(): Throwable = this

  override def getLocalizedMessage = getMessage

  override def getMessage = s"\nPrinting error:\n\nExpected:\n$expected\n\nFound:\n$found"
}
