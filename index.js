import { Elm } from "./src/Main.elm";
import cardBackUrl from 'url:./static/card-backs.svg';
import cardFrontUrl from 'url:./static/card-fronts.svg';


Elm.Main.init({
    node: document.getElementById('root')
    , flags: {
        cardBackUrl: cardBackUrl
        , cardFrontUrl: cardFrontUrl
    }
});