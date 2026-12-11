package currexx.clients.broker

import currexx.domain.types.EnumType
import io.circe.Codec
import io.circe.derivation.{Configuration, ConfiguredCodec}

object Broker extends EnumType[Broker](() => Broker.values)
enum Broker:
  case Oanda

// Names an account without its credentials, so that it can be stored and compared
final case class BrokerAccount(broker: Broker, id: String, demo: Boolean) derives Codec.AsObject

enum BrokerParameters(val broker: Broker) derives ConfiguredCodec:
  case Oanda(apiKey: String, demo: Boolean, accountId: String) extends BrokerParameters(Broker.Oanda)

  def account: BrokerAccount = this match
    case Oanda(_, demo, accountId) => BrokerAccount(broker, accountId, demo)

object BrokerParameters:
  given Configuration = Configuration.default
    .withDiscriminator("broker")
    .withTransformConstructorNames(_.toLowerCase)
