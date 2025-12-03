package apps.ul2025app84

import cs214.webapp.* 
import cs214.webapp.server.StateMachine
import scala.util.Try

class Logic extends StateMachine[Event, State, View]{
    override val appInfo: AppInfo = AppInfo(
        id = "ul2025app84",
        name = "KAWAYNE SHOGI",
        description = "Small version of shogi where each player moves a card.",
        year = 2025
    )

    val wire = apps.ul2025app84.Wire

    override def init(clients: Seq[UserId]): State =
        ???

    override def transition(state: State)(userId: UserId, event: Event): Try[Seq[Action[State]]] = 
        ???

    override def project(state: State)(userId: UserId): View = 
        ???
}
