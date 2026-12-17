package lila.ui

/** Site identity for page metadata (og:site_name, sitemap).
  * Initialised once at boot from the `net` config, so nothing hardcodes a domain.
  */
object SiteMeta:

  @volatile private var _name = "lichess.org"
  @volatile private var _domain = "lichess.org"
  @volatile private var _baseUrl = "https://lichess.org"

  def name: String = _name
  def domain: String = _domain
  def baseUrl: String = _baseUrl

  def init(name: String, domain: String, baseUrl: String): Unit =
    _name = name
    _domain = domain
    _baseUrl = baseUrl
