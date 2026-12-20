namespace Fonia.Ui.FuncUI

open Fonia
open global.Avalonia.Controls
open global.Avalonia.Controls.Primitives
open global.Avalonia.FuncUI.Builder
open global.Avalonia.FuncUI.Types

module FoniaAttr =

    /// <summary>
    /// The attribute that makes a control play a sound when it is clicked, placed where the control is in its window and pitched by its size.
    /// </summary>
    /// <param name="sound">The sound.</param>
    /// <returns>The attribute, for any control a click of a button reaches.</returns>
    let onClick (sound: Fonia.Sound) =
        AttrBuilder<_>.CreateProperty<Fonia.Sound>(Fonia.Ui.Sound.OnClickOfProperty, sound, ValueNone)

[<AutoOpen>]
module Attributes =

    type Button with

        /// <summary>
        /// Plays a sound when the button is clicked.
        /// </summary>
        /// <param name="sound">The sound.</param>
        /// <returns>The attribute.</returns>
        static member onClickSound(sound: Fonia.Sound) = FoniaAttr.onClick sound

    type ToggleButton with

        /// <summary>
        /// Plays a sound when the toggle button is clicked.
        /// </summary>
        /// <param name="sound">The sound.</param>
        /// <returns>The attribute.</returns>
        static member onClickSound(sound: Fonia.Sound) = FoniaAttr.onClick sound

    type CheckBox with

        /// <summary>
        /// Plays a sound when the check box is clicked.
        /// </summary>
        /// <param name="sound">The sound.</param>
        /// <returns>The attribute.</returns>
        static member onClickSound(sound: Fonia.Sound) = FoniaAttr.onClick sound

    type RadioButton with

        /// <summary>
        /// Plays a sound when the radio button is clicked.
        /// </summary>
        /// <param name="sound">The sound.</param>
        /// <returns>The attribute.</returns>
        static member onClickSound(sound: Fonia.Sound) = FoniaAttr.onClick sound
