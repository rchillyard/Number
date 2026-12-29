/*
 * Copyright (c) 2025. Phasmid Software
 */

package com.phasmidsoftware.number.algebra.core

/**
  * The `TypeSafe` trait provides mechanisms for querying the runtime type and 
  * hierarchical category of an implementing class. It is designed to enhance debugging 
  * and logging by offering detailed descriptive information about the implementing 
  * instance's type and category within its type hierarchy.
  */
trait TypeSafe:

  /**
    * Returns a simple string representation of the runtime type.
    * Useful for debugging and logging.
    *
    * @return the simple class name (e.g., "WholeNumber", "RationalNumber")
    */
  def typeName: String = getClass.getSimpleName

  /**
    * Returns the category of this value in the Valuable type hierarchy.
    *
    * NOTE each category overrides this (`Lazy`, `Eager`, `Structure`, `Nat`, `Complex`), since this package does not
    * know the eager types (#1026).
    *
    * @return a string indicating the high-level category (e.g., "Lazy", "Structure", "Nat", "Complex")
    */
  def category: String = "Valuable"

  /**
    * Returns a descriptive string combining category and type name.
    * Useful for debugging to understand both the hierarchy level and concrete type.
    *
    * @return a string in the format "Category.TypeName" (e.g., "Structure.WholeNumber")
    */
  def describe: String = s"$category.$typeName"

