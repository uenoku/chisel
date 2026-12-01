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

import scala.annotation.nowarn

class RegistrySpec extends AnyFlatSpec with Matchers with FileCheck {
  behavior.of("Registry")

  private class Foo extends Class
  private class Bar extends Class

  private object TaggedDomain extends Domain {
    override def fields = Seq("tags" -> Field.Registry(Field.String))
    def apply(tags: Property[_]): chisel3.domain.Type = super.apply(tags)
  }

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

        val local = Registry[Int]()
        items.insert(Property(1))
        local.insert(Property(2))
        result := local
        registries := Property(Seq(local))
      })
      .fileCheck() {
        """|CHECK:      input items : Registry<Integer>
           |CHECK-NEXT: output result : Registry<Integer>
           |CHECK-NEXT: output registries : List<Registry<Integer>>
           |CHECK:      registry local : Registry<Integer>
           |CHECK-NEXT: registry_insert items, Integer(1)
           |CHECK-NEXT: registry_insert local, Integer(2)
           |CHECK-NEXT: propassign result, local
           |CHECK-NEXT: propassign registries, List<Registry<Integer>>(local)
           |""".stripMargin
      }
  }

  it should "work in a Class" in {
    def design = new RawModule {
      Definition(new Class {
        override def desiredName = "Inserter"
        val items = IO(Input(Property[Registry[Int]]()))
        val value = IO(Input(Property[Int]()))
        val result = IO(Output(Property[Registry[Int]]()))
        val local = Registry[Int]()
        items.insert(value)
        local.insert(value)
        result := local
      })
    }
    def check(chirrtl: String): Unit = chirrtl.fileCheck() {
      """|CHECK:      class Inserter :
         |CHECK-NEXT:   input items : Registry<Integer>
         |CHECK-NEXT:   input value : Integer
         |CHECK-NEXT:   output result : Registry<Integer>
         |CHECK:        registry local : Registry<Integer>
         |CHECK-NEXT:   registry_insert items, value
         |CHECK-NEXT:   registry_insert local, value
         |CHECK-NEXT:   propassign result, local
         |""".stripMargin
    }
    check(ChiselStage.emitCHIRRTL(design))
    check(converted(design))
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
    ChiselStage
      .emitCHIRRTL(new RawModule {
        val in = IO(Input(TaggedDomain.Type()))
        val out = IO(Output(TaggedDomain.Type()))

        in.field.tags.asInstanceOf[Property[Registry[String]]].insert(Property("tag"))
        domain.define(out, TaggedDomain(Registry[String]()))
      })
      .fileCheck() {
        """|CHECK:      domain TaggedDomain :
           |CHECK-NEXT:   tags : Registry<String>
           |CHECK:      registry_insert in.tags, String("tag")
           |CHECK-NEXT: registry [[REG:.+]] : Registry<String>
           |CHECK-NEXT: domain [[D:.+]] of TaggedDomain([[REG]])
           |""".stripMargin
      }
  }

  @nowarn("cat=deprecation")
  private def converted(design: => RawModule): String = ChiselStage.convert(design).serialize

  it should "allocate distinct registries and keep their references" in {
    def design = new RawModule {
      val result = IO(Output(Property[Seq[Registry[Int]]]()))
      val first = Registry[Int]()
      val second = Registry[Int]()
      val nested = Registry[Seq[Registry[Int]]]()
      nested.insert(Property(Seq(first, second)))
      first.insert(Property(1))
      result := Property(Seq(first, second, first))
    }

    def check(chirrtl: String): Unit = chirrtl.fileCheck() {
      """|CHECK:      registry first : Registry<Integer>
         |CHECK-NEXT: registry second : Registry<Integer>
         |CHECK-NEXT: registry nested : Registry<List<Registry<Integer>>>
         |CHECK-NEXT: registry_insert nested, List<Registry<Integer>>(first, second)
         |CHECK-NEXT: registry_insert first, Integer(1)
         |CHECK-NEXT: propassign result, List<Registry<Integer>>(first, second, first)
         |""".stripMargin
    }
    check(ChiselStage.emitCHIRRTL(design))
    check(converted(design))
  }

  it should "reject reassignment of a registry declaration" in {
    assertError("Cannot reassign to read-only") {
      new RawModule {
        val first = Registry[Int]()
        val second = Registry[Int]()
        first := second
      }
    }
    assertError("Cannot reassign to read-only") {
      new RawModule {
        Definition(new Class {
          val first = Registry[Int]()
          val second = Registry[Int]()
          first := second
        })
      }
    }
  }

  it should "reject a registry that escapes its block" in {
    assertError("has escaped the scope of the block") {
      new RawModule {
        val result = IO(Output(Property[Registry[Int]]()))
        var local: Property[Registry[Int]] = null
        when(true.B) { local = Registry[Int]() }
        result := local
      }
    }
  }

  it should "reject invalid uses" in {
    assertError("field 'tags' expects Property[Registry[String]] but got Property[Registry<Integer>]") {
      new RawModule { TaggedDomain(Registry[Int]()) }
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

    assertTypeError("Property[Registry[Int]]().insert(Property[String]())")
    assertTypeError("Property[Seq[Int]]().insert(Property[Int]())")
  }
}
