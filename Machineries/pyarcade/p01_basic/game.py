from typing import override
import arcade


class GameView(arcade.Window):
    def __init__(self):
        super().__init__(500, 500, "HeyHey")

        player_texture = arcade.load_texture(
            ":resources:images/animated_characters/female_adventurer/femaleAdventurer_idle.png"
        )
        self.player_sprite = arcade.Sprite(player_texture)
        self.player_sprite.center_x = 100
        self.player_sprite.center_y = 100

        self.moving_D = False

    @override
    def on_key_press(self, symbol, modifiers):
        match symbol:
            case arcade.key.D:
                self.moving_D = True

    @override
    def on_key_release(self, symbol, modifiers):
        match symbol:
            case arcade.key.D:
                self.moving_D = False

    @override
    def on_update(self, delta_time):
        if self.moving_D:
            self.player_sprite.center_x += 100 * delta_time

    @override
    def on_draw(self):
        self.clear()
        arcade.draw_sprite(self.player_sprite)


def main():
    game_view = GameView()
    game_view.run()
