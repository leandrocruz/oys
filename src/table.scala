import zio.*
import zio.Console.*
import io.AnsiColor._

object table {

  def DefaultRender(row: Int, col: Column, value: String): Cell = {
    if(row == 0) {
      Cell(value).colored(BOLD)
    } else {
      Cell(value)
    }
  }

  case class Cell(value: String, color: Option[String] = None) {
    def colored(color: String) = this.copy(color = Some(color))
  }

  type CellRender = (Int, Column, String) => Cell

  case class Column(name: String)
  case class Row(values: Seq[String])

  case class Table(cols: Seq[Column], rows: Seq[Row], renderCell: CellRender) {
    
    def render(): String = {
      
      def sizeOf(col: Column): Int = {
        cols.zipWithIndex.map { case (c, index) => if(c == col) index else -1 } find { _ >= 0 } match {
          case None      => 20
          case Some(idx) => 
            if(rows.isEmpty) 
              cols.map(_.name).map(_.length()).max
            else
              rows.flatMap(row => row.values(idx).split("\n")).map(_.length()).max
        }
      }
      
      def header: Seq[String] = cols.map(_.name)
      def renderRow(index: Int, values: Seq[String], sizes: Map[Column, Int]): String = {

        val byNumber: Map[Int, Column] = cols.zipWithIndex.toMap.map(_.swap)

        def renderInnerRow(inner: Seq[String]): String = {
          val cells: Seq[String] = inner.zipWithIndex.map {
            case (value, n) =>
              val col  = byNumber(n)
              val cell = renderCell(index, col, value)
              val text = cell.value.padTo(sizeOf(col), ' ')
              cell.color.map(color => s"${color}$text${RESET}").getOrElse(text)
          }

          " " + cells.mkString("  ") //•
        }

        def combineLists[A](ss:List[A]*) = {
          val sa = ss.reverse;
          sa.tail.foldLeft(sa.head.map(List(_)))(_.zip(_).map(p=>p._2 :: p._1))
        }

        val count = values.map(_.split("\n").length).max
        
        val padded = values.map(_.split("\n").padTo(count, " ").toList).toList
        val combined = combineLists(padded*)

        combined.map(renderInnerRow).mkString("\n")
      }

      val sizes = cols.map(col => (col, sizeOf(col))).toMap
      val data = Seq(renderRow(0, header, sizes)) ++
      rows.zipWithIndex.map {
        case (row, index) => renderRow(index + 1, row.values, sizes)
      }

      data.mkString("\n")
    }
  }
}
