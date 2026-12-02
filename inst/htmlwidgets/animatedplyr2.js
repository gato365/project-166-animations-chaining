/* htmlwidgets binding: hand the payload from R to the player. */
HTMLWidgets.widget({
  name: "animatedplyr2",
  type: "output",
  factory: function (el, width, height) {
    return {
      renderValue: function (x) { Animatedplyr2.mount(el, x); },
      resize: function (width, height) {}
    };
  }
});
