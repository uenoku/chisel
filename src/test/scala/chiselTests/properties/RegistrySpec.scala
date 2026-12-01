// SPDX-License-Identifier: Apache-2.0

package chiselTests.properties

import chisel3._
import chisel3.domain.{Domain, Field}
import chisel3.experimental.hierarchy.Definition
import chisel3.properties.{Class, Property, Registry}
import chisel3.testing.scalatest.FileCheck
import circt.stage.ChiselStage
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import scala.annotation.nowarn

class RegistrySpec extends AnyFlatSpec with Matchers with FileCheck {
  behavior.of("Registry")

  private object TaggedDomain extends Domain {
    override def fields = Seq("tags" -> Field.Registry(Field.String))
    def apply(tags: Property[_]): chisel3.domain.Type = super.apply(tags)
  }

  @nowarn("cat=deprecation")
  private def converted(design: => RawModule): String = ChiselStage.convert(design).serialize

  it should "work in a RawModule and as a domain field" in {
    def design = new RawModule {
      val result = IO(Output(Property[Registry[Int]]()))
      val in = IO(Input(TaggedDomain.Type()))
      val out = IO(Output(TaggedDomain.Type()))

      val local = Registry[Int]()
      local.insert(Property(1))
      result := local
      in.field.tags.asInstanceOf[Property[Registry[String]]].insert(Property("tag"))
      domain.define(out, TaggedDomain(Registry[String]()))
    }

    def check(chirrtl: String): Unit = chirrtl.fileCheck() {
      """|CHECK:      output result : Registry<Integer>
         |CHECK:      registry local : Registry<Integer>
         |CHECK-NEXT: registry_insert local, Integer(1)
         |CHECK-NEXT: propassign result, local
         |CHECK-NEXT: registry_insert in.tags, String("tag")
         |CHECK-NEXT: registry [[REG:.+]] : Registry<String>
         |CHECK-NEXT: domain [[D:.+]] of TaggedDomain([[REG]])
         |""".stripMargin
    }
    val chirrtl = ChiselStage.emitCHIRRTL(design)
    chirrtl should include("tags : Registry<String>")
    check(chirrtl)
    check(converted(design))
  }

  it should "work in a Class" in {
    def design = new RawModule {
      Definition(new Class {
        override def desiredName = "Inserter"
        val value = IO(Input(Property[Int]()))
        val result = IO(Output(Property[Registry[Int]]()))
        val local = Registry[Int]()
        local.insert(value)
        result := local
      })
    }
    def check(chirrtl: String): Unit = chirrtl.fileCheck() {
      """|CHECK:      class Inserter :
         |CHECK-NEXT:   input value : Integer
         |CHECK-NEXT:   output result : Registry<Integer>
         |CHECK:        registry local : Registry<Integer>
         |CHECK-NEXT:   registry_insert local, value
         |CHECK-NEXT:   propassign result, local
         |""".stripMargin
    }
    check(ChiselStage.emitCHIRRTL(design))
    check(converted(design))
  }

}
