// SPDX-License-Identifier: Apache-2.0

package chiselTests.properties

import chisel3._
import chisel3.domain.{Domain, Field}
import chisel3.experimental.hierarchy.Definition
import chisel3.properties.{AnyClassType, Class, Path, Property, Registry}
import chisel3.testing.scalatest.FileCheck
import circt.stage.ChiselStage
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

object RegistrySpec {
  object GatedClockDomain extends Domain {
    override def fields = Seq(
      "name" -> Field.String,
      "clockGates" -> Field.Registry(Field.Path)
    )

    def apply(name: String): chisel3.domain.Type =
      super.apply(Property(name), Registry[Path]())
  }

  class ClockGate extends RawModule {
    val D = IO(Input(GatedClockDomain.Type()))
    val clock = IO(Input(Clock()))
    val gated = IO(Output(Clock()))
    associate(clock, D)
    associate(gated, D)
    gated := clock

    D.field.clockGates.asInstanceOf[Property[Registry[Path]]].insert(Property(Path(gated)))
  }
}

class RegistrySpec extends AnyFlatSpec with Matchers with FileCheck {
  import RegistrySpec._

  behavior.of("Registry")

  private def assertError(expectedMessage: String)(module: => RawModule): Unit = {
    val exception = intercept[ChiselException] {
      ChiselStage.emitCHIRRTL(module, Array("--throw-on-first-error"))
    }
    exception.getMessage should include(expectedMessage)
  }

  it should "support registry ports, allocation, insertion, and assignment" in {
    ChiselStage
      .emitCHIRRTL(new RawModule {
        val items = IO(Input(Property[Registry[Int]]()))
        val result = IO(Output(Property[Registry[Int]]()))
        val value = IO(Input(Property[Int]()))

        val local = Registry[Int]()
        items.insert(Property(1))
        local.insert(value)
        local.insert(value)
        result := local
      })
      .fileCheck() {
        """|CHECK:      input items : Registry<Integer>
           |CHECK-NEXT: output result : Registry<Integer>
           |CHECK-NEXT: input value : Integer
           |CHECK:      wire local : Registry<Integer>
           |CHECK-NEXT: propassign local, Registry<Integer>()
           |CHECK-NEXT: registry_insert items, Integer(1)
           |CHECK-NEXT: registry_insert local, value
           |CHECK-NEXT: registry_insert local, value
           |CHECK-NEXT: propassign result, local
           |""".stripMargin
      }
  }

  it should "support nested list and registry types" in {
    ChiselStage
      .emitCHIRRTL(new RawModule {
        val lists = IO(Input(Property[Registry[Seq[Int]]]()))
        val registries = IO(Output(Property[Seq[Registry[Int]]]()))

        val local = Registry[Int]()
        lists.insert(Property(Seq(1, 2)))
        registries := Property(Seq(local))
      })
      .fileCheck() {
        """|CHECK:      input lists : Registry<List<Integer>>
           |CHECK-NEXT: output registries : List<Registry<Integer>>
           |CHECK:      propassign local, Registry<Integer>()
           |CHECK-NEXT: registry_insert lists, List<Integer>(Integer(1), Integer(2))
           |CHECK-NEXT: propassign registries, List<Registry<Integer>>(local)
           |""".stripMargin
      }
  }

  private class Foo extends Class
  private class Bar extends Class

  it should "support registries of objects and AnyRef registries" in {
    ChiselStage
      .emitCHIRRTL(new RawModule {
        private val foo = Definition(new Foo)
        private val fooType = foo.getClassType

        val foos = IO(Input(Property[Registry[fooType.Type]]()))
        val refs = IO(Input(Property[Registry[AnyClassType]]()))
        val ref = IO(Input(Property[AnyClassType]()))

        val obj = Class.unsafeGetDynamicObject("Foo")
        foos.insert(obj.getReference)
        refs.insert(ref)
        refs.insert(obj.getReference)
      })
      .fileCheck() {
        """|CHECK:      input foos : Registry<Inst<Foo>>
           |CHECK-NEXT: input refs : Registry<AnyRef>
           |CHECK:      object [[OBJ:.+]] of Foo
           |CHECK-NEXT: registry_insert foos, [[OBJ]]
           |CHECK-NEXT: registry_insert refs, ref
           |CHECK-NEXT: wire [[CAST:.+]] : AnyRef
           |CHECK-NEXT: propassign [[CAST]], [[OBJ]]
           |CHECK-NEXT: registry_insert refs, [[CAST]]
           |""".stripMargin
      }
  }

  it should "support insertion into registries in classes" in {
    ChiselStage
      .emitCHIRRTL(new RawModule {
        Definition(new Class {
          override def desiredName = "Inserter"
          val items = IO(Input(Property[Registry[Int]]()))
          val value = IO(Input(Property[Int]()))
          items.insert(value)
          items.insert(Property(2))
        })
      })
      .fileCheck() {
        """|CHECK:      class Inserter :
           |CHECK-NEXT:   input items : Registry<Integer>
           |CHECK-NEXT:   input value : Integer
           |CHECK:        registry_insert items, value
           |CHECK-NEXT:   registry_insert items, Integer(2)
           |""".stripMargin
      }
  }

  it should "support registry domain fields" in {
    ChiselStage
      .emitCHIRRTL(new RawModule {
        override def desiredName = "Top"
        val clock = IO(Input(Clock()))
        val gated = IO(Output(Clock()))
        val A = IO(Output(GatedClockDomain.Type()))

        val d = GatedClockDomain("clk")
        domain.define(A, d)
        associate(clock, A)
        associate(gated, A)

        val gate = Module(new ClockGate)
        domain.define(gate.D, A)
        gate.clock := clock
        gated := gate.gated
      })
      .fileCheck() {
        """|CHECK:      domain GatedClockDomain :
           |CHECK-NEXT:   name : String
           |CHECK-NEXT:   clockGates : Registry<Path>
           |CHECK:      module ClockGate :
           |CHECK:        registry_insert D.clockGates, path("OMReferenceTarget:~|ClockGate>gated")
           |CHECK:      public module Top :
           |CHECK:        wire [[REGISTRY:.+]] : Registry<Path>
           |CHECK-NEXT:   propassign [[REGISTRY]], Registry<Path>()
           |CHECK-NEXT:   domain [[D:.+]] of GatedClockDomain(String("clk"), [[REGISTRY]])
           |""".stripMargin
      }
  }

  it should "reject a registry of the wrong type in a domain field" in {
    object BadDomain extends Domain {
      override def fields = Seq("clockGates" -> Field.Registry(Field.Path))
      def apply(registry: Property[_]): chisel3.domain.Type = super.apply(registry)
    }

    assertError("field 'clockGates' expects Property[Registry[Path]] but got Property[Registry<Integer>]") {
      new RawModule { BadDomain(Registry[Int]()) }
    }
  }

  it should "reject an element of the wrong class" in {
    assertError("registry element type Inst<Bar> does not match registry element type Inst<Foo>") {
      new RawModule {
        private val foo = Definition(new Foo)
        private val bar = Definition(new Bar)
        private val fooType = foo.getClassType

        val foos = IO(Input(Property[Registry[fooType.Type]]()))
        val target = IO(Input(bar.getPropertyType))
        foos.insert(target)
      }
    }
  }

  it should "reject reassignment to an allocated registry" in {
    assertError("Cannot reassign to read-only") {
      new RawModule {
        val other = IO(Input(Property[Registry[Int]]()))
        val local = Registry[Int]()
        local := other
      }
    }
  }

  it should "reject assignment between registries of different element types" in {
    assertError("Sink Property[Registry<AnyRef>] cannot be assigned from source Property[Registry<Inst<Foo>>]") {
      new RawModule {
        private val foo = Definition(new Foo)
        private val fooType = foo.getClassType

        val foos = IO(Input(Property[Registry[fooType.Type]]()))
        val refs = IO(Output(Property[Registry[AnyClassType]]()))
        refs := foos
      }
    }
  }

  it should "reject allocation in a class" in {
    assertError("Registry allocation is currently only supported in RawModules (not yet supported in Classes)") {
      new RawModule {
        Definition(new Class {
          val items = IO(Output(Property[Registry[Int]]()))
          items := Registry[Int]()
        })
      }
    }
  }

  it should "reject allocation and insertion inside when blocks" in {
    assertError("Registry allocation must be at the top level of a module") {
      new RawModule {
        when(true.B) { Registry[Int]() }
      }
    }
    assertError("Registry insertion must be at the top level of a module") {
      new RawModule {
        val items = IO(Input(Property[Registry[Int]]()))
        when(true.B) { items.insert(Property(1)) }
      }
    }
  }

  it should "reject insertion of mismatched Scala types and into non-registries" in {
    assertTypeError("Property[Registry[Int]]().insert(Property[String]())")
    assertTypeError("Property[Seq[Int]]().insert(Property[Int]())")
    assertTypeError("Property[Int]().insert(Property[Int]())")
  }
}
