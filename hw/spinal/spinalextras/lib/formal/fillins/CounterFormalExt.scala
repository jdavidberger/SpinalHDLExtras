package spinalextras.lib.formal.fillins

import spinal.lib.Counter
import spinalextras.lib.formal.{FormalProperties, FormalProperty, HasFormalProperties}

case class CounterFormalExt(counter : Counter) extends HasFormalProperties {
  override protected def formalProperties(): Seq[FormalProperty] = new FormalProperties(counter) {
    if(counter.start > 0) {
      addFormalProperty(counter.value >= counter.start, s"Counter should be more than or equal to ${counter.end}")
    }
    if(counter.value.maxValue != counter.end) {
      addFormalProperty(counter.value <= counter.end, s"Counter should be less than or equal to ${counter.end}")
    }
  }
}