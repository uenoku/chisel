// SPDX-License-Identifier: Apache-2.0

package chiselTests.properties

import chisel3._
import chisel3.domain.{Domain, Field}
import chisel3.experimental.hierarchy.Definition
import chisel3.properties.{AnyClassType, Class, Property, Registry}
import chisel3.testing.scalatest.FileCheck
import circt.stage.ChiselStage
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class RegistrySpec extends AnyFlatSpec with Matchers with FileCheck {
  behavior.of("Registry")

  private class Foo extends Class
  private class Bar extends Class

  private def assertError(expectedMessage: String)(module: => RawModule): Unit = {
    val exception = intercept[ChiselException] {
      ChiselStage.emitCHIRRTL(module, Array("--throw-on-first-error"))
    }
    exception.getMessage should include(expectedMessage)
  }

  it should "work in a RawModule" in {
    ChiselStage
      .emitCHIRRTL(new RawModule {
        val items = IO(Input(Property[Registry[Int]]()))
        val result = IO(Output(Property[Registry[Int]]()))
        val registries = IO(Output(Property[Seq[Registry[Int]]]()))
        val value = IO(Input(Property[Int]()))

        val local = Registry[Int]()
        items.insert(Property(1))
        local.insert(value)
        result := local
        registries := Property(Seq(local))
      })
      .fileCheck() {
        """|CHECK:      input items : Registry<Integer>
           |CHECK-NEXT: output result : Registry<Integer>
           |CHECK-NEXT: output registries : List<Registry<Integer>>
           |CHECK-NEXT: input value : Integer
           |CHECK:      wire local : Registry<Integer>
           |CHECK-NEXT: propassign local, Registry<Integer>()
           |CHECK-NEXT: registry_insert items, Integer(1)
           |CHECK-NEXT: registry_insert local, value
           |CHECK-NEXT: propassign result, local
           |CHECK-NEXT: propassign registries, List<Registry<Integer>>(local)
           |""".stripMargin
      }
  }

  it should "work in a Class" in {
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

  it should "work with ClassType and AnyClassType" in {
    ChiselStage
      .emitCHIRRTL(new RawModule {
        private val foo = Definition(new Foo)
        private val fooType = foo.getClassType

        val foos = IO(Input(Property[Registry[fooType.Type]]()))
        val refs = IO(Input(Property[Registry[AnyClassType]]()))

        val obj = Class.unsafeGetDynamicObject("Foo")
        foos.insert(obj.getReference)
        refs.insert(obj.getReference)
      })
      .fileCheck() {
        """|CHECK:      input foos : Registry<Inst<Foo>>
           |CHECK-NEXT: input refs : Registry<AnyRef>
           |CHECK:      object [[OBJ:.+]] of Foo
           |CHECK-NEXT: registry_insert foos, [[OBJ]]
           |CHECK-NEXT: registry_insert refs, [[OBJ]]
           |""".stripMargin
      }
  }

  it should "work as a domain field" in {
    object TaggedDomain extends Domain {
      override def fields = Seq("tags" -> Field.Registry(Field.String))
      def apply(): chisel3.domain.Type = super.apply(Registry[String]())
    }

    ChiselStage
      .emitCHIRRTL(new RawModule {
        val in = IO(Input(TaggedDomain.Type()))
        val out = IO(Output(TaggedDomain.Type()))

        in.field.tags.asInstanceOf[Property[Registry[String]]].insert(Property("tag"))
        domain.define(out, TaggedDomain())
      })
      .fileCheck() {
        """|CHECK:      domain TaggedDomain :
           |CHECK-NEXT:   tags : Registry<String>
           |CHECK:      registry_insert in.tags, String("tag")
           |CHECK-NEXT: wire [[REG:.+]] : Registry<String>
           |CHECK-NEXT: propassign [[REG]], Registry<String>()
           |CHECK-NEXT: domain [[D:.+]] of TaggedDomain([[REG]])
           |""".stripMargin
      }
  }

  it should "reject invalid uses" in {
    object BadDomain extends Domain {
      override def fields = Seq("tags" -> Field.Registry(Field.String))
      def apply(registry: Property[_]): chisel3.domain.Type = super.apply(registry)
    }
    assertError("field 'tags' expects Property[Registry[String]] but got Property[Registry<Integer>]") {
      new RawModule { BadDomain(Registry[Int]()) }
    }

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

    assertError("Property expressions are currently only supported in RawModules (not yet supported in Classes)") {
      new RawModule {
        Definition(new Class {
          val items = IO(Output(Property[Registry[Int]]()))
          items := Registry[Int]()
        })
      }
    }

    assertTypeError("Property[Registry[Int]]().insert(Property[String]())")
    assertTypeError("Property[Seq[Int]]().insert(Property[Int]())")
  }
}
